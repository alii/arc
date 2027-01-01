"use strict";

// node's web crypto, which a program only loads once it uses it

const internal = require("spark:internal");
const { TextDecoder, TextEncoder } = require("spark:encoding");
require("node:crypto");

// the script can change these
const { decode } = TextDecoder.prototype;
const { encode } = TextEncoder.prototype;

internal.addBinding("encoding_binding", () => ({
  decodeUTF8: (data, ignoreBOM, fatal) =>
    Reflect.apply(decode, new TextDecoder("utf-8", { ignoreBOM, fatal }), [data]),
  encodeUtf8String: (text) => Reflect.apply(encode, new TextEncoder(), [text]),
}));

const load = internal.port(require, {
  "internal/crypto/webcrypto": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayBufferIsView,
      ArrayIsArray,
      FunctionPrototypeCall,
      JSONParse,
      JSONStringify,
      ObjectDefineProperties,
      ObjectKeys,
      ObjectSetPrototypeOf,
      PromiseReject,
      PromiseResolve,
      ReflectApply,
      ReflectConstruct,
      SafeArrayIterator,
      StringPrototypeRepeat,
      StringPrototypeSlice,
      StringPrototypeStartsWith,
      SymbolIterator,
      SymbolToStringTag,
      TypedArrayPrototypeGetBuffer,
    } = primordials;

    const {
      kWebCryptoKeyFormatRaw,
      kWebCryptoKeyFormatPKCS8,
      kWebCryptoKeyFormatSPKI,
      kWebCryptoCipherEncrypt,
      kWebCryptoCipherDecrypt,
    } = internalBinding('crypto');

    const {
      decodeUTF8,
      encodeUtf8String,
    } = internalBinding('encoding_binding');

    const {
      codes: {
        ERR_ILLEGAL_CONSTRUCTOR,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_THIS,
      },
    } = require('internal/errors');

    const {
      CryptoKey,
      getCryptoKeyAlgorithm,
      getCryptoKeyExtractable,
      getCryptoKeyHandle,
      getCryptoKeyType,
      getCryptoKeyUsagesMask,
      hasCryptoKeyUsage,
      importGenericSecretKey,
      toPublicCryptoKey,
    } = require('internal/crypto/keys');

    const {
      asyncDigest,
    } = require('internal/crypto/hash');

    const {
      cleanupWebCryptoResult,
      getBlockSize,
      getUsagesFromMask,
      jobPromiseThen,
      normalizeAlgorithm,
      normalizeHashName,
      numBitsToBytes,
      prepareWebCryptoResult,
      validateAlgorithm,
      validateMaxBufferLength,
    } = require('internal/crypto/util');

    const {
      emitExperimentalWarning,
      kEnumerableProperty,
      lazyDOMException,
      setOwnProperty,
    } = require('internal/util');

    const {
      getRandomValues: _getRandomValues,
      randomUUID: _randomUUID,
    } = require('internal/crypto/random');

    const {
      isArrayBuffer,
      isPromise,
    } = require('internal/util/types');

    let webidl;

    function callSubtleCryptoMethod(fn, receiver, args) {
      try {
        const result = ReflectApply(fn, receiver, args);
        if (isPromise(result))
          return result;

        const shouldCleanupResult = prepareWebCryptoResult(result);
        try {
          return PromiseResolve(result);
        } finally {
          if (shouldCleanupResult)
            cleanupWebCryptoResult(result);
        }
      } catch (err) {
        return PromiseReject(err);
      }
    }

    const kArgumentContexts = [
      '1st argument',
      '2nd argument',
      '3rd argument',
      '4th argument',
      '5th argument',
      '6th argument',
      '7th argument',
    ];

    function prepareSubtleMethod(receiver, method, argLength, required) {
      if (receiver !== subtle) throw new ERR_INVALID_THIS('SubtleCrypto');

      webidl ??= require('internal/crypto/webidl');
      const prefix = `Failed to execute '${method}' on 'SubtleCrypto'`;
      webidl.requiredArguments(argLength, required, { prefix });
      return prefix;
    }

    function convertSubtleArgument(prefix, converter, value, index) {

      return webidl.converters[converter](value, {
        prefix,
        context: kArgumentContexts[index],
        code: undefined,
        enforceRange: undefined,
        clamp: undefined,
        allowShared: undefined,
        allowResizable: undefined,
      });
    }

    function digest(algorithm, data) {
      return callSubtleCryptoMethod(digestImpl, this, arguments);
    }

    function digestImpl(algorithm, data) {
      const prefix = prepareSubtleMethod(this, 'digest', arguments.length, 2);
      let i = 0;
      algorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', algorithm, i++);
      data = convertSubtleArgument(prefix, 'BufferSource', data, i++);

      const normalizedAlgorithm = normalizeAlgorithm(algorithm, 'digest');

      return FunctionPrototypeCall(asyncDigest, this, normalizedAlgorithm, data);
    }

    function randomUUID() {
      if (this !== crypto) throw new ERR_INVALID_THIS('Crypto');
      return _randomUUID();
    }

    function generateKey(
      algorithm,
      extractable,
      keyUsages) {
      return callSubtleCryptoMethod(generateKeyImpl, this, arguments);
    }

    function generateKeyImpl(
      algorithm,
      extractable,
      keyUsages) {
      const prefix = prepareSubtleMethod(this, 'generateKey', arguments.length, 3);
      let i = 0;
      algorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', algorithm, i++);
      extractable = convertSubtleArgument(prefix, 'boolean', extractable, i++);
      const usages = convertSubtleArgument(
        prefix, 'sequence<KeyUsage>', keyUsages, i++);

      const normalizedAlgorithm = normalizeAlgorithm(algorithm, 'generateKey');
      switch (normalizedAlgorithm.name) {
        case 'RSASSA-PKCS1-v1_5':

        case 'RSA-PSS':

        case 'RSA-OAEP':
          return require('internal/crypto/rsa')
            .rsaKeyGenerate(normalizedAlgorithm, extractable, usages);
        case 'Ed25519':

        case 'Ed448':

        case 'X25519':

        case 'X448':
          return require('internal/crypto/cfrg')
            .cfrgGenerateKey(normalizedAlgorithm, extractable, usages);
        case 'ECDSA':

        case 'ECDH':
          return require('internal/crypto/ec')
            .ecGenerateKey(normalizedAlgorithm, extractable, usages);
        case 'HMAC':
          return require('internal/crypto/mac')
            .hmacGenerateKey(normalizedAlgorithm, extractable, usages);
        case 'AES-CTR':

        case 'AES-CBC':

        case 'AES-GCM':

        case 'AES-OCB':

        case 'AES-KW':
          return require('internal/crypto/aes')
            .aesGenerateKey(normalizedAlgorithm, extractable, usages);
        case 'ChaCha20-Poly1305':
          return require('internal/crypto/chacha20_poly1305')
            .c20pGenerateKey(normalizedAlgorithm, extractable, usages);
        case 'ML-DSA-44':

        case 'ML-DSA-65':

        case 'ML-DSA-87':
          return require('internal/crypto/ml_dsa')
            .mlDsaGenerateKey(normalizedAlgorithm, extractable, usages);
        case 'ML-KEM-512':

        case 'ML-KEM-768':

        case 'ML-KEM-1024':
          return require('internal/crypto/ml_kem')
            .mlKemGenerateKey(normalizedAlgorithm, extractable, usages);
        case 'MLKEM768-P256':

        case 'MLKEM768-X25519':

        case 'MLKEM1024-P384':
          return require('internal/crypto/kem_hybrids')
            .kemHybridGenerateKey(normalizedAlgorithm, extractable, usages);
        case 'KMAC128':

        case 'KMAC256':
          return require('internal/crypto/mac')
            .kmacGenerateKey(normalizedAlgorithm, extractable, usages);

        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }

      }
    }

    function deriveBits(algorithm, baseKey, length = null) {
      return callSubtleCryptoMethod(deriveBitsImpl, this, arguments);
    }

    function deriveBitsImpl(algorithm, baseKey, length = null) {
      const prefix = prepareSubtleMethod(this, 'deriveBits', arguments.length, 2);
      let i = 0;
      algorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', algorithm, i++);
      baseKey = convertSubtleArgument(prefix, 'CryptoKey', baseKey, i++);
      if (length !== null) {
        length = webidl.converters['unsigned long'](length, {
          prefix,
          context: kArgumentContexts[i++],
          enforceRange: true,
        });
      }

      const normalizedAlgorithm = normalizeAlgorithm(algorithm, 'deriveBits');
      if (!hasCryptoKeyUsage(baseKey, 'deriveBits')) {
        throw lazyDOMException(
          'baseKey does not have deriveBits usage',
          'InvalidAccessError');
      }
      if (getCryptoKeyAlgorithm(baseKey).name !== normalizedAlgorithm.name)
        throw lazyDOMException('Key algorithm mismatch', 'InvalidAccessError');
      switch (normalizedAlgorithm.name) {
        case 'X25519':

        case 'X448':

        case 'ECDH':
          return require('internal/crypto/diffiehellman')
            .ecdhDeriveBits(normalizedAlgorithm, baseKey, length);
        case 'HKDF':
          return require('internal/crypto/hkdf')
            .hkdfDeriveBits(normalizedAlgorithm, baseKey, length);
        case 'PBKDF2':
          return require('internal/crypto/pbkdf2')
            .pbkdf2DeriveBits(normalizedAlgorithm, baseKey, length);
        case 'Argon2d':

        case 'Argon2i':

        case 'Argon2id':
          return require('internal/crypto/argon2')
            .argon2DeriveBits(normalizedAlgorithm, baseKey, length);

        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }

      }
    }

    function getKeyLength(algorithm) {
      validateAlgorithm(algorithm, 'get key length');
      const { name, length, hash } = algorithm;
      switch (name) {
        case 'AES-CTR':
        case 'AES-CBC':
        case 'AES-GCM':
        case 'AES-OCB':
        case 'AES-KW':
          if (length !== 128 && length !== 192 && length !== 256)
            throw lazyDOMException('Invalid key length', 'OperationError');

          return length;
        case 'HMAC':
          if (length === 0)
            throw new ERR_INVALID_ARG_VALUE('algorithm.length', length, 'must not be zero');
          if (length === undefined) {
            return getBlockSize(hash?.name);
          }

          if (typeof length === 'number' && length !== 0) {
            return length;
          }

          throw lazyDOMException('Invalid key length', 'OperationError');
        case 'KMAC128':
        case 'KMAC256':
          if (typeof length === 'number') {
            return length;
          }

          return name === 'KMAC128' ? 128 : 256;
        case 'HKDF':
        case 'PBKDF2':
        case 'Argon2d':
        case 'Argon2i':
        case 'Argon2id':
          return null;
        case 'ChaCha20-Poly1305':
          return 256;
      }
    }

    function getSharedKeyLength({ name }) {
      switch (name) {
        case 'ML-KEM-512':

        case 'ML-KEM-768':

        case 'ML-KEM-1024':

        case 'MLKEM768-P256':

        case 'MLKEM768-X25519':

        case 'MLKEM1024-P384':
          return 256;

        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }

      }
    }

    function canImportRawSecret(algorithm, sharedKeyLength) {
      switch (algorithm.name) {
        case 'AES-OCB':
        case 'AES-KW':
        case 'AES-GCM':
        case 'AES-CTR':
        case 'AES-CBC':
          return sharedKeyLength === 128 ||
                 sharedKeyLength === 192 ||
                 sharedKeyLength === 256;
        case 'ChaCha20-Poly1305':
          return sharedKeyLength === 256;
        case 'HKDF':
        case 'PBKDF2':
        case 'Argon2i':
        case 'Argon2d':
        case 'Argon2id':
          return true;
        case 'HMAC':
          if (sharedKeyLength === 0)
            return false;

        case 'KMAC128':
        case 'KMAC256':
          return algorithm.length === undefined ||
                 numBitsToBytes(algorithm.length) * 8 === sharedKeyLength;
        default:
          return false;
      }
    }

    function deriveKey(
      algorithm,
      baseKey,
      derivedKeyType,
      extractable,
      keyUsages) {
      return callSubtleCryptoMethod(deriveKeyImpl, this, arguments);
    }

    function deriveKeyImpl(
      algorithm,
      baseKey,
      derivedKeyType,
      extractable,
      keyUsages) {
      const prefix = prepareSubtleMethod(this, 'deriveKey', arguments.length, 5);
      let i = 0;
      algorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', algorithm, i++);
      baseKey = convertSubtleArgument(prefix, 'CryptoKey', baseKey, i++);
      derivedKeyType = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', derivedKeyType, i++);
      extractable = convertSubtleArgument(prefix, 'boolean', extractable, i++);
      const usages = convertSubtleArgument(
        prefix, 'sequence<KeyUsage>', keyUsages, i++);

      const normalizedAlgorithm = normalizeAlgorithm(algorithm, 'deriveBits');
      const normalizedDerivedKeyAlgorithmImport =
        normalizeAlgorithm(derivedKeyType, 'importKey');
      const normalizedDerivedKeyAlgorithmLength =
        normalizeAlgorithm(derivedKeyType, 'get key length');
      if (!hasCryptoKeyUsage(baseKey, 'deriveKey')) {
        throw lazyDOMException(
          'baseKey does not have deriveKey usage',
          'InvalidAccessError');
      }
      if (getCryptoKeyAlgorithm(baseKey).name !== normalizedAlgorithm.name)
        throw lazyDOMException('Key algorithm mismatch', 'InvalidAccessError');

      const length = getKeyLength(normalizedDerivedKeyAlgorithmLength);
      let secret;
      switch (normalizedAlgorithm.name) {
        case 'X25519':

        case 'X448':

        case 'ECDH':
          secret = require('internal/crypto/diffiehellman')
            .ecdhDeriveBits(normalizedAlgorithm, baseKey, length);
          break;
        case 'HKDF':
          secret = require('internal/crypto/hkdf')
            .hkdfDeriveBits(normalizedAlgorithm, baseKey, length);
          break;
        case 'PBKDF2':
          secret = require('internal/crypto/pbkdf2')
            .pbkdf2DeriveBits(normalizedAlgorithm, baseKey, length);
          break;
        case 'Argon2d':

        case 'Argon2i':

        case 'Argon2id':
          secret = require('internal/crypto/argon2')
            .argon2DeriveBits(normalizedAlgorithm, baseKey, length);
          break;

        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }

      }

      return jobPromiseThen(secret, (secret) => FunctionPrototypeCall(
        importKeySync,
        this,
        'raw-secret',
        secret,
        normalizedDerivedKeyAlgorithmImport,
        extractable,
        usages,
      ));
    }

    function exportKeySpki(key) {
      let exporter;
      switch (getCryptoKeyAlgorithm(key).name) {
        case 'RSASSA-PKCS1-v1_5':

        case 'RSA-PSS':

        case 'RSA-OAEP':
          exporter = require('internal/crypto/rsa').rsaExportKey;
          break;
        case 'ECDSA':

        case 'ECDH':
          exporter = require('internal/crypto/ec').ecExportKey;
          break;
        case 'Ed25519':

        case 'Ed448':

        case 'X25519':

        case 'X448':
          exporter = require('internal/crypto/cfrg').cfrgExportKey;
          break;
        case 'ML-DSA-44':

        case 'ML-DSA-65':

        case 'ML-DSA-87':
          exporter = require('internal/crypto/ml_dsa').mlDsaExportKey;
          break;
        case 'ML-KEM-512':

        case 'ML-KEM-768':

        case 'ML-KEM-1024':
          exporter = require('internal/crypto/ml_kem').mlKemExportKey;
          break;
        default:
          return undefined;
      }

      if (getCryptoKeyType(key) !== 'public')
        throw lazyDOMException('Key must be a public key', 'InvalidAccessError');

      return exporter(key, kWebCryptoKeyFormatSPKI);
    }

    function exportKeyPkcs8(key) {
      let exporter;
      switch (getCryptoKeyAlgorithm(key).name) {
        case 'RSASSA-PKCS1-v1_5':

        case 'RSA-PSS':

        case 'RSA-OAEP':
          exporter = require('internal/crypto/rsa').rsaExportKey;
          break;
        case 'ECDSA':

        case 'ECDH':
          exporter = require('internal/crypto/ec').ecExportKey;
          break;
        case 'Ed25519':

        case 'Ed448':

        case 'X25519':

        case 'X448':
          exporter = require('internal/crypto/cfrg').cfrgExportKey;
          break;
        case 'ML-DSA-44':

        case 'ML-DSA-65':

        case 'ML-DSA-87':
          exporter = require('internal/crypto/ml_dsa').mlDsaExportKey;
          break;
        case 'ML-KEM-512':

        case 'ML-KEM-768':

        case 'ML-KEM-1024':
          exporter = require('internal/crypto/ml_kem').mlKemExportKey;
          break;
        default:
          return undefined;
      }

      if (getCryptoKeyType(key) !== 'private')
        throw lazyDOMException('Key must be a private key', 'InvalidAccessError');

      return exporter(key, kWebCryptoKeyFormatPKCS8);
    }

    function exportKeyRawPublic(key, format) {
      let exporter;
      let exportFormat = kWebCryptoKeyFormatRaw;
      switch (getCryptoKeyAlgorithm(key).name) {
        case 'ECDSA':

        case 'ECDH':
          exporter = require('internal/crypto/ec').ecExportKey;
          break;
        case 'Ed25519':

        case 'Ed448':

        case 'X25519':

        case 'X448':
          exporter = require('internal/crypto/cfrg').cfrgExportKey;
          break;
        case 'ML-DSA-44':

        case 'ML-DSA-65':

        case 'ML-DSA-87':

          if (format !== 'raw-public') {
            return undefined;
          }
          exporter = require('internal/crypto/ml_dsa').mlDsaExportKey;
          break;
        case 'ML-KEM-512':

        case 'ML-KEM-768':

        case 'ML-KEM-1024':

          if (format !== 'raw-public') {
            return undefined;
          }
          exporter = require('internal/crypto/ml_kem').mlKemExportKey;
          break;
        case 'MLKEM768-P256':

        case 'MLKEM768-X25519':

        case 'MLKEM1024-P384':
          if (format !== 'raw-public') {
            return undefined;
          }
          exporter = require('internal/crypto/kem_hybrids').kemHybridExportKey;
          exportFormat = format;
          break;
        default:
          return undefined;
      }

      if (getCryptoKeyType(key) !== 'public')
        throw lazyDOMException('Key must be a public key', 'InvalidAccessError');

      return exporter(key, exportFormat);
    }

    function exportKeyRawSeed(key) {
      let exporter;
      let exportFormat = kWebCryptoKeyFormatRaw;
      switch (getCryptoKeyAlgorithm(key).name) {
        case 'ML-DSA-44':

        case 'ML-DSA-65':

        case 'ML-DSA-87':
          exporter = require('internal/crypto/ml_dsa').mlDsaExportKey;
          break;
        case 'ML-KEM-512':

        case 'ML-KEM-768':

        case 'ML-KEM-1024':
          exporter = require('internal/crypto/ml_kem').mlKemExportKey;
          break;
        case 'MLKEM768-P256':

        case 'MLKEM768-X25519':

        case 'MLKEM1024-P384':
          exporter = require('internal/crypto/kem_hybrids').kemHybridExportKey;
          exportFormat = 'raw-seed';
          break;
        default:
          return undefined;
      }

      if (getCryptoKeyType(key) !== 'private')
        throw lazyDOMException('Key must be a private key', 'InvalidAccessError');

      return exporter(key, exportFormat);
    }

    function exportKeyRawSecret(key, format) {
      switch (getCryptoKeyAlgorithm(key).name) {
        case 'AES-CTR':

        case 'AES-CBC':

        case 'AES-GCM':

        case 'AES-KW':

        case 'HMAC':
          return TypedArrayPrototypeGetBuffer(getCryptoKeyHandle(key).export());
        case 'AES-OCB':

        case 'KMAC128':

        case 'KMAC256':

        case 'ChaCha20-Poly1305':
          if (format === 'raw-secret') {
            return TypedArrayPrototypeGetBuffer(getCryptoKeyHandle(key).export());
          }
          return undefined;
        default:
          return undefined;
      }
    }

    function exportKeyJWK(key) {
      const algorithm = getCryptoKeyAlgorithm(key);
      let alg;
      switch (algorithm.name) {
        case 'RSASSA-PKCS1-v1_5': {
          alg = normalizeHashName(
            algorithm.hash.name,
            normalizeHashName.kContextJwkRsa);
          break;
        }
        case 'RSA-PSS': {
          alg = normalizeHashName(
            algorithm.hash.name,
            normalizeHashName.kContextJwkRsaPss);
          break;
        }
        case 'RSA-OAEP': {
          alg = normalizeHashName(
            algorithm.hash.name,
            normalizeHashName.kContextJwkRsaOaep);
          break;
        }
        case 'ECDSA':

        case 'ECDH':

        case 'X25519':

        case 'X448':

        case 'ML-DSA-44':

        case 'ML-DSA-65':

        case 'ML-DSA-87':

        case 'ML-KEM-512':

        case 'ML-KEM-768':

        case 'ML-KEM-1024':
          break;
        case 'MLKEM768-P256':

        case 'MLKEM768-X25519':

        case 'MLKEM1024-P384':
          return require('internal/crypto/kem_hybrids')
            .kemHybridExportKey(key, 'jwk');
        case 'Ed25519':

        case 'Ed448':
          alg = algorithm.name;
          break;
        case 'AES-CTR':

        case 'AES-CBC':

        case 'AES-GCM':

        case 'AES-OCB':

        case 'AES-KW':
          alg = require('internal/crypto/aes')
            .getAlgorithmName(algorithm.name, algorithm.length);
          break;
        case 'ChaCha20-Poly1305':
          alg = 'C20P';
          break;
        case 'HMAC': {
          alg = normalizeHashName(
            algorithm.hash.name,
            normalizeHashName.kContextJwkHmac);
          break;
        }
        case 'KMAC128':
          alg = 'K128';
          break;
        case 'KMAC256': {
          alg = 'K256';
          break;
        }
        default:
          return undefined;
      }

      const parameters = {
        key_ops: getUsagesFromMask(getCryptoKeyUsagesMask(key)),
        ext: getCryptoKeyExtractable(key),
        alg,
      };
      if (alg === undefined) delete parameters.alg;

      try {
        return getCryptoKeyHandle(key).exportJwk(parameters, true);
      } catch (err) {
        throw lazyDOMException(
          'The operation failed for an operation-specific reason',
          { name: 'OperationError', cause: err });
      }
    }

    function exportKeySync(format, key) {
      const algorithm = getCryptoKeyAlgorithm(key);
      try {
        normalizeAlgorithm(algorithm, 'exportKey');
      } catch {
        throw lazyDOMException(
          `${algorithm.name} key export is not supported`, 'NotSupportedError');
      }

      if (!getCryptoKeyExtractable(key))
        throw lazyDOMException('key is not extractable', 'InvalidAccessError');

      const type = getCryptoKeyType(key);
      let result;
      switch (format) {
        case 'spki': {
          result = exportKeySpki(key);
          break;
        }
        case 'pkcs8': {
          result = exportKeyPkcs8(key);
          break;
        }
        case 'jwk': {
          result = exportKeyJWK(key);
          break;
        }
        case 'raw-secret': {
          if (type === 'secret') {
            result = exportKeyRawSecret(key, format);
          }
          break;
        }
        case 'raw-public': {
          result = exportKeyRawPublic(key, format);
          break;
        }
        case 'raw-seed': {
          result = exportKeyRawSeed(key);
          break;
        }
        case 'raw': {
          if (type === 'secret') {
            result = exportKeyRawSecret(key, format);
          } else {
            result = exportKeyRawPublic(key, format);
          }
          break;
        }
      }

      if (!result) {
        throw lazyDOMException(
          `Unable to export ${algorithm.name} ${type} key using ${format} format`,
          'NotSupportedError');
      }

      return result;
    }

    function exportKey(format, key) {
      return callSubtleCryptoMethod(exportKeyImpl, this, arguments);
    }

    function exportKeyImpl(format, key) {
      const prefix = prepareSubtleMethod(this, 'exportKey', arguments.length, 2);
      let i = 0;
      format = convertSubtleArgument(prefix, 'KeyFormat', format, i++);
      key = convertSubtleArgument(prefix, 'CryptoKey', key, i++);

      return exportKeySync(format, key);
    }

    function safeArrayIterator() {
      return new SafeArrayIterator(this);
    }

    function detachFromUserPrototypes(value) {
      if (value === null || typeof value !== 'object')
        return;

      ObjectSetPrototypeOf(value, null);

      if (ArrayIsArray(value)) {
        setOwnProperty(value, SymbolIterator, safeArrayIterator);
        for (let n = 0; n < value.length; n++)
          detachFromUserPrototypes(value[n]);
        return;
      }

      const keys = ObjectKeys(value);
      for (let n = 0; n < keys.length; n++)
        detachFromUserPrototypes(value[keys[n]]);
    }

    function parseJwk(data) {
      let key;
      try {

        const json = decodeUTF8(data, false, true);
        const result = JSONParse(json);
        detachFromUserPrototypes(result);
        key = webidl.converters.JsonWebKey(result);
      } catch (err) {
        throw lazyDOMException(
          'Invalid wrapped JWK key',
          { name: 'DataError', cause: err });
      }

      if (key.kty === undefined) {
        throw lazyDOMException(
          'Invalid wrapped JWK key',
          'DataError');
      }

      return key;
    }

    function aliasKeyFormat(format, alias) {
      return format === alias ? 'raw' : format;
    }

    function importKeySync(format, keyData, algorithm, extractable, usages) {
      let result;
      switch (algorithm.name) {
        case 'RSASSA-PKCS1-v1_5':

        case 'RSA-PSS':

        case 'RSA-OAEP':
          result = require('internal/crypto/rsa')
            .rsaImportKey(
              format,
              keyData,
              algorithm,
              extractable,
              usages);
          break;
        case 'ECDSA':

        case 'ECDH':
          format = aliasKeyFormat(format, 'raw-public');
          result = require('internal/crypto/ec')
            .ecImportKey(
              format,
              keyData,
              algorithm,
              extractable,
              usages);
          break;
        case 'Ed25519':

        case 'Ed448':

        case 'X25519':

        case 'X448':
          format = aliasKeyFormat(format, 'raw-public');
          result = require('internal/crypto/cfrg')
            .cfrgImportKey(
              format,
              keyData,
              algorithm,
              extractable,
              usages);
          break;
        case 'HMAC':

        case 'KMAC128':

        case 'KMAC256':
          result = require('internal/crypto/mac')
            .macImportKey(
              format,
              keyData,
              algorithm,
              extractable,
              usages);
          break;
        case 'AES-CTR':

        case 'AES-CBC':

        case 'AES-GCM':

        case 'AES-KW':

        case 'AES-OCB':
          result = require('internal/crypto/aes')
            .aesImportKey(
              algorithm,
              format,
              keyData,
              extractable,
              usages);
          break;
        case 'ChaCha20-Poly1305':
          result = require('internal/crypto/chacha20_poly1305')
            .c20pImportKey(
              algorithm,
              format,
              keyData,
              extractable,
              usages);
          break;
        case 'HKDF':

        case 'PBKDF2':
          format = aliasKeyFormat(format, 'raw-secret');
          result = importGenericSecretKey(
            algorithm,
            format,
            keyData,
            extractable,
            usages);
          break;
        case 'Argon2d':

        case 'Argon2i':

        case 'Argon2id':
          if (format === 'raw-secret') {
            result = importGenericSecretKey(
              algorithm,
              format,
              keyData,
              extractable,
              usages);
          }
          break;
        case 'ML-DSA-44':

        case 'ML-DSA-65':

        case 'ML-DSA-87':
          result = require('internal/crypto/ml_dsa')
            .mlDsaImportKey(
              format,
              keyData,
              algorithm,
              extractable,
              usages);
          break;
        case 'ML-KEM-512':

        case 'ML-KEM-768':

        case 'ML-KEM-1024':
          result = require('internal/crypto/ml_kem')
            .mlKemImportKey(
              format,
              keyData,
              algorithm,
              extractable,
              usages);
          break;
        case 'MLKEM768-P256':

        case 'MLKEM768-X25519':

        case 'MLKEM1024-P384':
          result = require('internal/crypto/kem_hybrids')
            .kemHybridImportKey(format, keyData, algorithm, extractable, usages);
          break;
      }

      if (!result) {
        throw lazyDOMException(
          `Unable to import ${algorithm.name} using ${format} format`,
          'NotSupportedError');
      }

      const type = getCryptoKeyType(result);
      if ((type === 'secret' || type === 'private') && getCryptoKeyUsagesMask(result) === 0) {
        throw lazyDOMException(
          `Usages cannot be empty when importing a ${type} key.`,
          'SyntaxError');
      }

      return result;
    }

    function importKey(
      format,
      keyData,
      algorithm,
      extractable,
      keyUsages) {
      return callSubtleCryptoMethod(importKeyImpl, this, arguments);
    }

    function importKeyImpl(
      format,
      keyData,
      algorithm,
      extractable,
      keyUsages) {
      const prefix = prepareSubtleMethod(this, 'importKey', arguments.length, 5);
      let i = 0;
      format = convertSubtleArgument(prefix, 'KeyFormat', format, i++);
      const type = ArrayBufferIsView(keyData) || isArrayBuffer(keyData) ?
        'BufferSource' : 'JsonWebKey';
      keyData = convertSubtleArgument(prefix, type, keyData, i++);
      algorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', algorithm, i++);
      extractable = convertSubtleArgument(prefix, 'boolean', extractable, i++);
      const usages = convertSubtleArgument(
        prefix, 'sequence<KeyUsage>', keyUsages, i++);

      const normalizedAlgorithm = normalizeAlgorithm(algorithm, 'importKey');

      if ((format === 'jwk') !== (type === 'JsonWebKey')) {
        throw new ERR_INVALID_ARG_TYPE(
          'keyData', format === 'jwk' ? 'JsonWebKey' : 'BufferSource', keyData);
      }

      return FunctionPrototypeCall(
        importKeySync,
        this,
        format,
        keyData,
        normalizedAlgorithm,
        extractable,
        usages,
      );
    }

    function wrapKey(format, key, wrappingKey, wrapAlgorithm) {
      return callSubtleCryptoMethod(wrapKeyImpl, this, arguments);
    }

    function wrapKeyImpl(format, key, wrappingKey, wrapAlgorithm) {
      const prefix = prepareSubtleMethod(this, 'wrapKey', arguments.length, 4);
      let i = 0;
      format = convertSubtleArgument(prefix, 'KeyFormat', format, i++);
      key = convertSubtleArgument(prefix, 'CryptoKey', key, i++);
      wrappingKey = convertSubtleArgument(prefix, 'CryptoKey', wrappingKey, i++);
      const algorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', wrapAlgorithm, i++);
      let normalizedAlgorithm;
      try {
        normalizedAlgorithm = normalizeAlgorithm(algorithm, 'wrapKey');
      } catch {
        normalizedAlgorithm = normalizeAlgorithm(algorithm, 'encrypt');
      }

      if (normalizedAlgorithm.name !== getCryptoKeyAlgorithm(wrappingKey).name)
        throw lazyDOMException('Key algorithm mismatch', 'InvalidAccessError');

      if (!hasCryptoKeyUsage(wrappingKey, 'wrapKey'))
        throw lazyDOMException(
          'Unable to use this key to wrapKey', 'InvalidAccessError');

      const exportedKey = exportKeySync(format, key);
      let bytes = exportedKey;

      if (format === 'jwk') {

        detachFromUserPrototypes(exportedKey);
        const json = JSONStringify(exportedKey);

        if (normalizedAlgorithm.name === 'AES-KW' && json.length % 8 !== 0) {
          bytes = encodeUtf8String(
            json + StringPrototypeRepeat(' ', 8 - (json.length % 8)));
        } else {
          bytes = encodeUtf8String(json);
        }
      }

      return cipherOrWrap(
        kWebCryptoCipherEncrypt,
        normalizedAlgorithm,
        wrappingKey,
        bytes);
    }

    function unwrapKey(
      format,
      wrappedKey,
      unwrappingKey,
      unwrapAlgorithm,
      unwrappedKeyAlgorithm,
      extractable,
      keyUsages) {
      return callSubtleCryptoMethod(unwrapKeyImpl, this, arguments);
    }

    function unwrapKeyImpl(
      format,
      wrappedKey,
      unwrappingKey,
      unwrapAlgorithm,
      unwrappedKeyAlgorithm,
      extractable,
      keyUsages) {
      const prefix = prepareSubtleMethod(this, 'unwrapKey', arguments.length, 7);
      let i = 0;
      format = convertSubtleArgument(prefix, 'KeyFormat', format, i++);
      wrappedKey = convertSubtleArgument(prefix, 'BufferSource', wrappedKey, i++);
      unwrappingKey = convertSubtleArgument(
        prefix, 'CryptoKey', unwrappingKey, i++);
      const algorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', unwrapAlgorithm, i++);
      unwrappedKeyAlgorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', unwrappedKeyAlgorithm, i++);
      extractable = convertSubtleArgument(prefix, 'boolean', extractable, i++);
      const usages = convertSubtleArgument(
        prefix, 'sequence<KeyUsage>', keyUsages, i++);

      let normalizedAlgorithm;
      try {
        normalizedAlgorithm = normalizeAlgorithm(algorithm, 'unwrapKey');
      } catch {
        normalizedAlgorithm = normalizeAlgorithm(algorithm, 'decrypt');
      }

      const normalizedKeyAlgorithm =
        normalizeAlgorithm(unwrappedKeyAlgorithm, 'importKey');

      if (normalizedAlgorithm.name !== getCryptoKeyAlgorithm(unwrappingKey).name)
        throw lazyDOMException('Key algorithm mismatch', 'InvalidAccessError');

      if (!hasCryptoKeyUsage(unwrappingKey, 'unwrapKey'))
        throw lazyDOMException(
          'Unable to use this key to unwrapKey', 'InvalidAccessError');

      const bytes = cipherOrWrap(
        kWebCryptoCipherDecrypt,
        normalizedAlgorithm,
        unwrappingKey,
        wrappedKey);

      return jobPromiseThen(bytes, (bytes) => {
        let keyData = bytes;
        if (format === 'jwk') {
          keyData = parseJwk(bytes);
        }

        return FunctionPrototypeCall(
          importKeySync,
          this,
          format,
          keyData,
          normalizedKeyAlgorithm,
          extractable,
          usages,
        );
      });
    }

    function signVerify(algorithm, key, data, signature) {
      const operation = signature !== undefined ? 'verify' : 'sign';
      const normalizedAlgorithm = normalizeAlgorithm(algorithm, operation);

      if (normalizedAlgorithm.name !== getCryptoKeyAlgorithm(key).name)
        throw lazyDOMException('Key algorithm mismatch', 'InvalidAccessError');

      if (!hasCryptoKeyUsage(key, operation))
        throw lazyDOMException(
          `Unable to use this key to ${operation}`, 'InvalidAccessError');

      switch (normalizedAlgorithm.name) {
        case 'RSA-PSS':

        case 'RSASSA-PKCS1-v1_5':
          return require('internal/crypto/rsa')
            .rsaSignVerify(key, data, normalizedAlgorithm, signature);
        case 'ECDSA':
          return require('internal/crypto/ec')
            .ecdsaSignVerify(key, data, normalizedAlgorithm, signature);
        case 'Ed25519':

        case 'Ed448':

          return require('internal/crypto/cfrg')
            .eddsaSignVerify(key, data, normalizedAlgorithm, signature);
        case 'HMAC':
          return require('internal/crypto/mac')
            .hmacSignVerify(key, data, normalizedAlgorithm, signature);
        case 'ML-DSA-44':

        case 'ML-DSA-65':

        case 'ML-DSA-87':
          return require('internal/crypto/ml_dsa')
            .mlDsaSignVerify(key, data, normalizedAlgorithm, signature);
        case 'KMAC128':

        case 'KMAC256':
          return require('internal/crypto/mac')
            .kmacSignVerify(key, data, normalizedAlgorithm, signature);

        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }

      }
    }

    function sign(algorithm, key, data) {
      return callSubtleCryptoMethod(signImpl, this, arguments);
    }

    function signImpl(algorithm, key, data) {
      const prefix = prepareSubtleMethod(this, 'sign', arguments.length, 3);
      let i = 0;
      algorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', algorithm, i++);
      key = convertSubtleArgument(prefix, 'CryptoKey', key, i++);
      data = convertSubtleArgument(prefix, 'BufferSource', data, i++);

      return signVerify(algorithm, key, data);
    }

    function verify(algorithm, key, signature, data) {
      return callSubtleCryptoMethod(verifyImpl, this, arguments);
    }

    function verifyImpl(algorithm, key, signature, data) {
      const prefix = prepareSubtleMethod(this, 'verify', arguments.length, 4);
      let i = 0;
      algorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', algorithm, i++);
      key = convertSubtleArgument(prefix, 'CryptoKey', key, i++);
      signature = convertSubtleArgument(prefix, 'BufferSource', signature, i++);
      data = convertSubtleArgument(prefix, 'BufferSource', data, i++);

      return signVerify(algorithm, key, data, signature);
    }

    function cipherOrWrap(mode, normalizedAlgorithm, key, data) {

      validateMaxBufferLength(data, 'data');

      switch (normalizedAlgorithm.name) {
        case 'RSA-OAEP':
          return require('internal/crypto/rsa')
            .rsaCipher(mode, key, data, normalizedAlgorithm);
        case 'AES-CTR':

        case 'AES-CBC':

        case 'AES-GCM':

        case 'AES-OCB':

        case 'AES-KW':
          return require('internal/crypto/aes')
            .aesCipher(mode, key, data, normalizedAlgorithm);
        case 'ChaCha20-Poly1305':
          return require('internal/crypto/chacha20_poly1305')
            .c20pCipher(mode, key, data, normalizedAlgorithm);

        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }

      }
    }

    function encrypt(algorithm, key, data) {
      return callSubtleCryptoMethod(encryptImpl, this, arguments);
    }

    function encryptImpl(algorithm, key, data) {
      const prefix = prepareSubtleMethod(this, 'encrypt', arguments.length, 3);
      let i = 0;
      algorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', algorithm, i++);
      key = convertSubtleArgument(prefix, 'CryptoKey', key, i++);
      data = convertSubtleArgument(prefix, 'BufferSource', data, i++);

      const normalizedAlgorithm = normalizeAlgorithm(algorithm, 'encrypt');

      if (normalizedAlgorithm.name !== getCryptoKeyAlgorithm(key).name)
        throw lazyDOMException('Key algorithm mismatch', 'InvalidAccessError');

      if (!hasCryptoKeyUsage(key, 'encrypt'))
        throw lazyDOMException(
          'Unable to use this key to encrypt', 'InvalidAccessError');

      return cipherOrWrap(
        kWebCryptoCipherEncrypt,
        normalizedAlgorithm,
        key,
        data,
      );
    }

    function decrypt(algorithm, key, data) {
      return callSubtleCryptoMethod(decryptImpl, this, arguments);
    }

    function decryptImpl(algorithm, key, data) {
      const prefix = prepareSubtleMethod(this, 'decrypt', arguments.length, 3);
      let i = 0;
      algorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', algorithm, i++);
      key = convertSubtleArgument(prefix, 'CryptoKey', key, i++);
      data = convertSubtleArgument(prefix, 'BufferSource', data, i++);

      const normalizedAlgorithm = normalizeAlgorithm(algorithm, 'decrypt');

      if (normalizedAlgorithm.name !== getCryptoKeyAlgorithm(key).name)
        throw lazyDOMException('Key algorithm mismatch', 'InvalidAccessError');

      if (!hasCryptoKeyUsage(key, 'decrypt'))
        throw lazyDOMException(
          'Unable to use this key to decrypt', 'InvalidAccessError');

      return cipherOrWrap(
        kWebCryptoCipherDecrypt,
        normalizedAlgorithm,
        key,
        data,
      );
    }

    function getPublicKey(key, keyUsages) {
      return callSubtleCryptoMethod(getPublicKeyImpl, this, arguments);
    }

    function getPublicKeyImpl(key, keyUsages) {
      emitExperimentalWarning('The getPublicKey Web Crypto API method');
      const prefix = prepareSubtleMethod(this, 'getPublicKey', arguments.length, 2);
      let i = 0;
      key = convertSubtleArgument(prefix, 'CryptoKey', key, i++);
      const usages = convertSubtleArgument(
        prefix, 'sequence<KeyUsage>', keyUsages, i++);

      const type = getCryptoKeyType(key);
      if (type !== 'private')
        throw lazyDOMException('key must be a private key',
                               type === 'secret' ? 'NotSupportedError' : 'InvalidAccessError');

      switch (getCryptoKeyAlgorithm(key).name) {
        case 'MLKEM768-P256':
        case 'MLKEM768-X25519':
        case 'MLKEM1024-P384':
          return require('internal/crypto/kem_hybrids')
            .kemHybridGetPublicKey(key, usages);
      }

      return toPublicCryptoKey(key, usages);
    }

    function encapsulateBits(encapsulationAlgorithm, encapsulationKey) {
      return callSubtleCryptoMethod(encapsulateBitsImpl, this, arguments);
    }

    function encapsulateBitsImpl(encapsulationAlgorithm, encapsulationKey) {
      emitExperimentalWarning('The encapsulateBits Web Crypto API method');
      const prefix = prepareSubtleMethod(
        this, 'encapsulateBits', arguments.length, 2);
      let i = 0;
      encapsulationAlgorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', encapsulationAlgorithm, i++);
      encapsulationKey = convertSubtleArgument(
        prefix, 'CryptoKey', encapsulationKey, i++);

      const normalizedEncapsulationAlgorithm =
        normalizeAlgorithm(encapsulationAlgorithm, 'encapsulate');
      const keyAlgorithm = getCryptoKeyAlgorithm(encapsulationKey);

      if (normalizedEncapsulationAlgorithm.name !== keyAlgorithm.name) {
        throw lazyDOMException(
          'key algorithm mismatch',
          'InvalidAccessError');
      }

      if (!hasCryptoKeyUsage(encapsulationKey, 'encapsulateBits')) {
        throw lazyDOMException(
          'encapsulationKey does not have encapsulateBits usage',
          'InvalidAccessError');
      }

      switch (keyAlgorithm.name) {
        case 'ML-KEM-512':
        case 'ML-KEM-768':
        case 'ML-KEM-1024':
          return require('internal/crypto/ml_kem')
            .mlKemEncapsulate(encapsulationKey);
        case 'MLKEM768-P256':

        case 'MLKEM768-X25519':

        case 'MLKEM1024-P384':
          return require('internal/crypto/kem_hybrids')
            .kemHybridEncaps(encapsulationKey);

        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }

      }
    }

    function encapsulateKey(
      encapsulationAlgorithm,
      encapsulationKey,
      sharedKeyAlgorithm,
      extractable,
      keyUsages) {
      return callSubtleCryptoMethod(encapsulateKeyImpl, this, arguments);
    }

    function encapsulateKeyImpl(
      encapsulationAlgorithm,
      encapsulationKey,
      sharedKeyAlgorithm,
      extractable,
      keyUsages) {
      emitExperimentalWarning('The encapsulateKey Web Crypto API method');
      const prefix = prepareSubtleMethod(
        this, 'encapsulateKey', arguments.length, 5);
      let i = 0;
      encapsulationAlgorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', encapsulationAlgorithm, i++);
      encapsulationKey = convertSubtleArgument(
        prefix, 'CryptoKey', encapsulationKey, i++);
      sharedKeyAlgorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', sharedKeyAlgorithm, i++);
      extractable = convertSubtleArgument(prefix, 'boolean', extractable, i++);
      const usages = convertSubtleArgument(
        prefix, 'sequence<KeyUsage>', keyUsages, i++);

      const normalizedEncapsulationAlgorithm =
        normalizeAlgorithm(encapsulationAlgorithm, 'encapsulate');
      const normalizedSharedKeyAlgorithm =
        normalizeAlgorithm(sharedKeyAlgorithm, 'importKey');
      const keyAlgorithm = getCryptoKeyAlgorithm(encapsulationKey);

      if (normalizedEncapsulationAlgorithm.name !== keyAlgorithm.name) {
        throw lazyDOMException(
          'key algorithm mismatch',
          'InvalidAccessError');
      }

      if (!hasCryptoKeyUsage(encapsulationKey, 'encapsulateKey')) {
        throw lazyDOMException(
          'encapsulationKey does not have encapsulateKey usage',
          'InvalidAccessError');
      }

      let encapsulatedBits;
      switch (keyAlgorithm.name) {
        case 'ML-KEM-512':
        case 'ML-KEM-768':
        case 'ML-KEM-1024':
          encapsulatedBits = require('internal/crypto/ml_kem')
            .mlKemEncapsulate(encapsulationKey);
          break;
        case 'MLKEM768-P256':

        case 'MLKEM768-X25519':

        case 'MLKEM1024-P384':
          encapsulatedBits = require('internal/crypto/kem_hybrids')
            .kemHybridEncaps(encapsulationKey);
          break;

        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }

      }

      return jobPromiseThen(encapsulatedBits, (encapsulatedBits) => {
        const sharedKey = FunctionPrototypeCall(
          importKeySync,
          this,
          'raw-secret',
          encapsulatedBits.sharedKey,
          normalizedSharedKeyAlgorithm,
          extractable,
          usages,
        );

        return {
          ciphertext: encapsulatedBits.ciphertext,
          sharedKey,
        };
      });
    }

    function decapsulateBits(decapsulationAlgorithm, decapsulationKey, ciphertext) {
      return callSubtleCryptoMethod(decapsulateBitsImpl, this, arguments);
    }

    function decapsulateBitsImpl(decapsulationAlgorithm, decapsulationKey, ciphertext) {
      emitExperimentalWarning('The decapsulateBits Web Crypto API method');
      const prefix = prepareSubtleMethod(
        this, 'decapsulateBits', arguments.length, 3);
      let i = 0;
      decapsulationAlgorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', decapsulationAlgorithm, i++);
      decapsulationKey = convertSubtleArgument(
        prefix, 'CryptoKey', decapsulationKey, i++);
      ciphertext = convertSubtleArgument(prefix, 'BufferSource', ciphertext, i++);

      const normalizedDecapsulationAlgorithm =
        normalizeAlgorithm(decapsulationAlgorithm, 'decapsulate');
      const keyAlgorithm = getCryptoKeyAlgorithm(decapsulationKey);

      if (normalizedDecapsulationAlgorithm.name !== keyAlgorithm.name) {
        throw lazyDOMException(
          'key algorithm mismatch',
          'InvalidAccessError');
      }

      if (!hasCryptoKeyUsage(decapsulationKey, 'decapsulateBits')) {
        throw lazyDOMException(
          'decapsulationKey does not have decapsulateBits usage',
          'InvalidAccessError');
      }

      switch (keyAlgorithm.name) {
        case 'ML-KEM-512':
        case 'ML-KEM-768':
        case 'ML-KEM-1024':
          return require('internal/crypto/ml_kem')
            .mlKemDecapsulate(decapsulationKey, ciphertext);
        case 'MLKEM768-P256':

        case 'MLKEM768-X25519':

        case 'MLKEM1024-P384':
          return require('internal/crypto/kem_hybrids')
            .kemHybridDecaps(decapsulationKey, ciphertext);

        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }

      }
    }

    function decapsulateKey(
      decapsulationAlgorithm,
      decapsulationKey,
      ciphertext,
      sharedKeyAlgorithm,
      extractable,
      keyUsages) {
      return callSubtleCryptoMethod(decapsulateKeyImpl, this, arguments);
    }

    function decapsulateKeyImpl(
      decapsulationAlgorithm,
      decapsulationKey,
      ciphertext,
      sharedKeyAlgorithm,
      extractable,
      keyUsages) {
      emitExperimentalWarning('The decapsulateKey Web Crypto API method');
      const prefix = prepareSubtleMethod(
        this, 'decapsulateKey', arguments.length, 6);
      let i = 0;
      decapsulationAlgorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', decapsulationAlgorithm, i++);
      decapsulationKey = convertSubtleArgument(
        prefix, 'CryptoKey', decapsulationKey, i++);
      ciphertext = convertSubtleArgument(prefix, 'BufferSource', ciphertext, i++);
      sharedKeyAlgorithm = convertSubtleArgument(
        prefix, 'AlgorithmIdentifier', sharedKeyAlgorithm, i++);
      extractable = convertSubtleArgument(prefix, 'boolean', extractable, i++);
      const usages = convertSubtleArgument(
        prefix, 'sequence<KeyUsage>', keyUsages, i++);

      const normalizedDecapsulationAlgorithm =
        normalizeAlgorithm(decapsulationAlgorithm, 'decapsulate');
      const normalizedSharedKeyAlgorithm =
        normalizeAlgorithm(sharedKeyAlgorithm, 'importKey');
      const keyAlgorithm = getCryptoKeyAlgorithm(decapsulationKey);

      if (normalizedDecapsulationAlgorithm.name !== keyAlgorithm.name) {
        throw lazyDOMException(
          'key algorithm mismatch',
          'InvalidAccessError');
      }

      if (!hasCryptoKeyUsage(decapsulationKey, 'decapsulateKey')) {
        throw lazyDOMException(
          'decapsulationKey does not have decapsulateKey usage',
          'InvalidAccessError');
      }

      let decapsulatedBits;
      switch (keyAlgorithm.name) {
        case 'ML-KEM-512':
        case 'ML-KEM-768':
        case 'ML-KEM-1024':
          decapsulatedBits = require('internal/crypto/ml_kem')
            .mlKemDecapsulate(decapsulationKey, ciphertext);
          break;
        case 'MLKEM768-P256':

        case 'MLKEM768-X25519':

        case 'MLKEM1024-P384':
          decapsulatedBits = require('internal/crypto/kem_hybrids')
            .kemHybridDecaps(decapsulationKey, ciphertext);
          break;

        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }

      }

      return jobPromiseThen(decapsulatedBits, (decapsulatedBits) => FunctionPrototypeCall(
        importKeySync,
        this,
        'raw-secret',
        decapsulatedBits,
        normalizedSharedKeyAlgorithm,
        extractable,
        usages,
      ));
    }

    class SubtleCrypto {
      constructor() {
        throw new ERR_ILLEGAL_CONSTRUCTOR();
      }

      static supports(operation, algorithm, lengthOrAdditionalAlgorithm = null) {
        emitExperimentalWarning('The supports Web Crypto API method');
        webidl ??= require('internal/crypto/webidl');
        const prefix = "Failed to execute 'supports' on 'SubtleCrypto'";
        webidl.requiredArguments(arguments.length, 2, { prefix });

        operation = webidl.converters.DOMString(operation, {
          prefix,
          context: '1st argument',
        });
        algorithm = webidl.converters.AlgorithmIdentifier(algorithm, {
          prefix,
          context: '2nd argument',
        });

        let length = null;
        let additionalAlgorithm;
        if (lengthOrAdditionalAlgorithm === null ||
            typeof lengthOrAdditionalAlgorithm === 'number') {
          if (lengthOrAdditionalAlgorithm !== null) {
            length = webidl.converters['unsigned long'](lengthOrAdditionalAlgorithm, {
              prefix,
              context: '3rd argument',
              enforceRange: true,
            });
          }
        } else {
          additionalAlgorithm = webidl.converters.AlgorithmIdentifier(
            lengthOrAdditionalAlgorithm, { prefix, context: '3rd argument' });
        }

        switch (operation) {
          case 'decapsulateBits':
          case 'decapsulateKey':
          case 'decrypt':
          case 'deriveBits':
          case 'deriveKey':
          case 'digest':
          case 'encapsulateBits':
          case 'encapsulateKey':
          case 'encrypt':
          case 'exportKey':
          case 'generateKey':
          case 'getPublicKey':
          case 'importKey':
          case 'sign':
          case 'unwrapKey':
          case 'verify':
          case 'wrapKey':
            break;
          default:
            return false;
        }

        if (additionalAlgorithm !== undefined && operation === 'deriveKey') {
          if (!check('importKey', additionalAlgorithm)) {
            return false;
          }

          try {
            length = getKeyLength(normalizeAlgorithm(additionalAlgorithm, 'get key length'));
          } catch {
            return false;
          }

          operation = 'deriveBits';
        } else if (additionalAlgorithm !== undefined && operation === 'wrapKey') {
          if (!check('exportKey', additionalAlgorithm)) {
            return false;
          }
        } else if (additionalAlgorithm !== undefined && operation === 'unwrapKey') {
          if (!check('importKey', additionalAlgorithm)) {
            return false;
          }
        } else if (operation === 'getPublicKey') {
          let normalizedAlgorithm;
          try {
            normalizedAlgorithm = normalizeAlgorithm(algorithm, 'exportKey');
          } catch {
            return false;
          }

          switch (StringPrototypeSlice(normalizedAlgorithm.name, 0, 2)) {
            case 'ML':
            case 'SL':
            case 'RS':
            case 'EC':
            case 'Ed':
            case 'X2':
            case 'X4':
              return true;
            default:
              return false;
          }
        } else if (additionalAlgorithm !== undefined &&
                   (operation === 'encapsulateKey' || operation === 'decapsulateKey')) {
          let sharedKeyLength;
          let normalizedAdditionalAlgorithm;
          try {
            const normalizedAlgorithm =
              normalizeAlgorithm(algorithm, 'get shared key length');
            sharedKeyLength = getSharedKeyLength(normalizedAlgorithm);
            normalizedAdditionalAlgorithm = normalizeAlgorithm(additionalAlgorithm, 'importKey');
            validateAlgorithm(normalizedAdditionalAlgorithm, 'importKey');
          } catch {
            return false;
          }

          if (!canImportRawSecret(normalizedAdditionalAlgorithm, sharedKeyLength))
            return false;
        }

        try {
          return check(operation, algorithm, length);
        } catch {
          return false;
        }
      }
    }

    function check(op, alg, length) {
      if (op === 'encapsulateBits' || op === 'encapsulateKey') {
        op = 'encapsulate';
      }

      if (op === 'decapsulateBits' || op === 'decapsulateKey') {
        op = 'decapsulate';
      }

      let normalizedAlgorithm;
      try {
        normalizedAlgorithm = normalizeAlgorithm(alg, op);
        validateAlgorithm(normalizedAlgorithm, op);
      } catch {
        if (op === 'wrapKey') {
          return check('encrypt', alg);
        }

        if (op === 'unwrapKey') {
          return check('decrypt', alg);
        }

        return false;
      }

      switch (op) {
        case 'digest':
        case 'decapsulate':
        case 'decrypt':
        case 'encapsulate':
        case 'encrypt':
        case 'exportKey':
        case 'importKey':
        case 'sign':
        case 'unwrapKey':
        case 'verify':
        case 'wrapKey':
          return true;
        case 'deriveBits': {
          if (normalizedAlgorithm.name === 'HKDF') {
            require('internal/crypto/hkdf')
              .validateHkdfDeriveBitsLength(length, normalizedAlgorithm.hash);
          }

          if (normalizedAlgorithm.name === 'PBKDF2') {
            require('internal/crypto/pbkdf2').validatePbkdf2DeriveBits(normalizedAlgorithm, length);
          }

          if (StringPrototypeStartsWith(normalizedAlgorithm.name, 'Argon2')) {
            require('internal/crypto/argon2').validateArgon2DeriveBitsLength(length);
          }

          if (normalizedAlgorithm.name === 'X25519' && length > 256) {
            return false;
          }

          if (normalizedAlgorithm.name === 'X448' && length > 448) {
            return false;
          }

          if (normalizedAlgorithm.name === 'ECDH') {
            const namedCurve = getCryptoKeyAlgorithm(normalizedAlgorithm.public).namedCurve;
            const maxLength = {
              '__proto__': null,
              'P-256': 256,
              'P-384': 384,
              'P-521': 528,
            }[namedCurve];

            if (length > maxLength) {
              return false;
            }
          }

          return true;
        }
        case 'generateKey': {
          if (
            normalizedAlgorithm.name === 'HMAC' &&
            normalizedAlgorithm.length === undefined &&
            StringPrototypeStartsWith(normalizedAlgorithm.hash.name, 'SHA3-')
          ) {
            return false;
          }

          return true;
        }

        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }

      }
    }

    const subtle = ReflectConstruct(function() {}, [], SubtleCrypto);

    class Crypto {
      constructor() {
        throw new ERR_ILLEGAL_CONSTRUCTOR();
      }

      get subtle() {
        if (this !== crypto) throw new ERR_INVALID_THIS('Crypto');
        return subtle;
      }
    }
    const crypto = ReflectConstruct(function() {}, [], Crypto);

    function getRandomValues(array) {
      if (this !== crypto) throw new ERR_INVALID_THIS('Crypto');

      webidl ??= require('internal/crypto/webidl');
      const prefix = "Failed to execute 'getRandomValues' on 'Crypto'";
      webidl.requiredArguments(arguments.length, 1, { prefix });

      array = convertSubtleArgument(prefix, 'ArrayBufferView', array, 0);
      return _getRandomValues(array);
    }

    ObjectDefineProperties(
      Crypto.prototype, {
        [SymbolToStringTag]: {
          __proto__: null,
          enumerable: false,
          configurable: true,
          writable: false,
          value: 'Crypto',
        },
        subtle: kEnumerableProperty,
        getRandomValues: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: getRandomValues,
        },
        randomUUID: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: randomUUID,
        },
      });

    ObjectDefineProperties(
      SubtleCrypto.prototype, {
        [SymbolToStringTag]: {
          __proto__: null,
          enumerable: false,
          configurable: true,
          writable: false,
          value: 'SubtleCrypto',
        },
        encrypt: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: encrypt,
        },
        decrypt: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: decrypt,
        },
        sign: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: sign,
        },
        verify: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: verify,
        },
        digest: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: digest,
        },
        generateKey: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: generateKey,
        },
        deriveKey: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: deriveKey,
        },
        deriveBits: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: deriveBits,
        },
        importKey: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: importKey,
        },
        exportKey: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: exportKey,
        },
        wrapKey: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: wrapKey,
        },
        unwrapKey: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: unwrapKey,
        },
        getPublicKey: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: getPublicKey,
        },
        encapsulateBits: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: encapsulateBits,
        },
        encapsulateKey: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: encapsulateKey,
        },
        decapsulateBits: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: decapsulateBits,
        },
        decapsulateKey: {
          __proto__: null,
          enumerable: true,
          configurable: true,
          writable: true,
          value: decapsulateKey,
        },
      });

    ObjectDefineProperties(SubtleCrypto, {
      supports: kEnumerableProperty,
    });

    module.exports = {
      Crypto,
      CryptoKey,
      SubtleCrypto,
      crypto,
    };
  },

  "internal/crypto/webcrypto_util": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePushApply,
      SafeSet,
    } = primordials;

    const {
      KeyObjectHandle,
      kKeyFormatDER,
      kKeyFormatJWK,
      kKeyEncodingPKCS8,
      kKeyEncodingSPKI,
      kKeyTypePublic,
      kKeyTypePrivate,
      kKeyTypeSecret,
    } = internalBinding('crypto');

    const {
      hasAnyNotIn,
      validateKeyOps,
      toUsagesSet,
    } = require('internal/crypto/util');

    const {
      lazyDOMException,
    } = require('internal/util');

    function verifyAcceptableKeyUse(subject, usagesSet, allowed) {
      if (hasAnyNotIn(usagesSet, allowed)) {
        throw lazyDOMException(
          `Unsupported key usage for ${subject} key`,
          'SyntaxError');
      }
    }

    function validateKeyUsages(usages, allowed, subject) {
      const usagesSet = toUsagesSet(usages);
      verifyAcceptableKeyUse(subject, usagesSet, allowed);
      return usagesSet;
    }

    function validateUsagesNotEmpty(usagesSet) {
      if (usagesSet.size === 0) {
        throw lazyDOMException(
          'Usages cannot be empty when creating a key.',
          'SyntaxError');
      }
      return usagesSet;
    }

    function getUsagesUnion(usagesSet, usages) {
      const newset = new SafeSet();
      for (let n = 0; n < usages.length; n++) {
        if (usagesSet.has(usages[n]))
          newset.add(usages[n]);
      }
      return newset;
    }

    function getKeyPairUsages(usagesSet, allowed) {
      return {
        public: getUsagesUnion(usagesSet, allowed.public),
        private: getUsagesUnion(usagesSet, allowed.private),
      };
    }

    function createKeyUsages(publicUsages, privateUsages) {
      const keygen = [];
      ArrayPrototypePushApply(keygen, publicUsages);
      ArrayPrototypePushApply(keygen, privateUsages);
      return {
        __proto__: null,
        public: publicUsages,
        private: privateUsages,
        keygen,
      };
    }

    function importDerKey(keyData, isPublic) {
      const handle = new KeyObjectHandle();
      const keyType = isPublic ? kKeyTypePublic : kKeyTypePrivate;
      const encoding = isPublic ? kKeyEncodingSPKI : kKeyEncodingPKCS8;
      try {
        handle.init(keyType, keyData, kKeyFormatDER, encoding, null, null);
      } catch (err) {
        throw lazyDOMException(
          'Invalid keyData', { name: 'DataError', cause: err });
      }
      return handle;
    }

    function validateJwk(keyData, kty, extractable, usagesSet, expectedUse) {
      if (typeof keyData.kty !== 'string')
        throw lazyDOMException('Invalid keyData', 'DataError');
      if (keyData.kty !== kty)
        throw lazyDOMException('Invalid JWK "kty" Parameter', 'DataError');
      switch (kty) {
        case 'RSA':
          if (typeof keyData.n !== 'string' ||
              typeof keyData.e !== 'string' ||
              (keyData.d !== undefined && typeof keyData.d !== 'string'))
            throw lazyDOMException('Invalid keyData', 'DataError');
          if (typeof keyData.d === 'string' &&
              (typeof keyData.p !== 'string' ||
               typeof keyData.q !== 'string' ||
               typeof keyData.dp !== 'string' ||
               typeof keyData.dq !== 'string' ||
               typeof keyData.qi !== 'string'))
            throw lazyDOMException('Invalid keyData', 'DataError');
          break;
        case 'EC':
          if (typeof keyData.crv !== 'string' ||
              typeof keyData.x !== 'string' ||
              typeof keyData.y !== 'string' ||
              (keyData.d !== undefined && typeof keyData.d !== 'string'))
            throw lazyDOMException('Invalid keyData', 'DataError');
          break;
        case 'OKP':
          if (typeof keyData.crv !== 'string' ||
              typeof keyData.x !== 'string' ||
              (keyData.d !== undefined && typeof keyData.d !== 'string'))
            throw lazyDOMException('Invalid keyData', 'DataError');
          break;
        case 'oct':
          if (typeof keyData.k !== 'string')
            throw lazyDOMException('Invalid keyData', 'DataError');
          break;
        case 'AKP':
          if (typeof keyData.alg !== 'string' ||
              typeof keyData.pub !== 'string' ||
              (keyData.priv !== undefined && typeof keyData.priv !== 'string'))
            throw lazyDOMException('Invalid keyData', 'DataError');
          break;

        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }

      }
      if (usagesSet.size > 0 && keyData.use !== undefined) {
        if (keyData.use !== expectedUse)
          throw lazyDOMException('Invalid JWK "use" Parameter', 'DataError');
      }
      validateKeyOps(keyData.key_ops, usagesSet);
      if (keyData.ext !== undefined &&
          keyData.ext === false &&
          extractable === true) {
        throw lazyDOMException(
          'JWK "ext" Parameter and extractable mismatch',
          'DataError');
      }
    }

    function importJwkKey(isPublic, keyData) {
      const handle = new KeyObjectHandle();
      const keyType = isPublic ? kKeyTypePublic : kKeyTypePrivate;
      try {
        handle.init(keyType, keyData, kKeyFormatJWK, null, null, null);
      } catch (err) {
        throw lazyDOMException(
          'Invalid keyData', { name: 'DataError', cause: err });
      }
      return handle;
    }

    function importRawKey(isPublic, keyData, format, name, namedCurve) {
      const handle = new KeyObjectHandle();
      const keyType = isPublic ? kKeyTypePublic : kKeyTypePrivate;
      try {
        handle.init(keyType, keyData, format, name ?? null, null, namedCurve ?? null);
      } catch (err) {
        throw lazyDOMException(
          'Invalid keyData', { name: 'DataError', cause: err });
      }
      return handle;
    }

    function importSecretKey(keyData) {
      const handle = new KeyObjectHandle();
      handle.init(kKeyTypeSecret, keyData);
      return handle;
    }

    function importJwkSecretKey(keyData) {
      const handle = new KeyObjectHandle();
      try {
        handle.init(kKeyTypeSecret, keyData, kKeyFormatJWK, null, null);
      } catch (err) {
        throw lazyDOMException(
          'Invalid keyData', { name: 'DataError', cause: err });
      }
      return handle;
    }

    module.exports = {
      createKeyUsages,
      getKeyPairUsages,
      importDerKey,
      importJwkKey,
      importJwkSecretKey,
      importRawKey,
      importSecretKey,
      validateJwk,
      validateKeyUsages,
      validateUsagesNotEmpty,
      verifyAcceptableKeyUse,
    };
  },

  "internal/crypto/webidl": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeIncludes,
      ArrayPrototypePush,
      ArrayPrototypeToSorted,
      MathPow,
      NumberParseInt,
      ObjectPrototypeHasOwnProperty,
      ObjectSetPrototypeOf,
      StringPrototypeCharCodeAt,
      StringPrototypeSplit,
      StringPrototypeToLowerCase,
      TypedArrayPrototypeIncludes,
    } = primordials;

    const {
      lazyDOMException,
      kEmptyObject,
    } = require('internal/util');
    const {
      getCryptoKeyAlgorithm,
      getCryptoKeyType,
      isCryptoKey,
    } = require('internal/crypto/keys');
    const {
      bigIntArrayToUnsignedInt,
      validateMaxBufferLength,
      getBufferSourceByteLength,
      getBufferSourceBytes,
      getHashes,
      isFips,
      kNamedCurveAliases,
      validateKmacKeyLength,
    } = require('internal/crypto/util');
    const {
      converters: webidl,
      createDictionaryConverter,
      createEnumConverter,
      createInterfaceConverter,
      createSequenceConverter,
      requiredArguments,
      type,
    } = require('internal/webidl');

    function validateByteLength(buf, name, target) {
      if (getBufferSourceByteLength(buf) !== target) {
        throw lazyDOMException(
          `${name} must contain exactly ${target} bytes`,
          'OperationError');
      }
    }

    function AESLengthValidator(V, dict) {
      if (V !== 128 && V !== 192 && V !== 256)
        throw lazyDOMException(
          'AES key length must be 128, 192, or 256 bits',
          'OperationError');
    }

    function namedCurveValidator(V, dict) {
      if (!ObjectPrototypeHasOwnProperty(kNamedCurveAliases, V))
        throw lazyDOMException(
          'Unrecognized namedCurve',
          'NotSupportedError');
    }

    const converters = { __proto__: null, ...webidl };

    converters.AlgorithmIdentifier = (V, opts) => {

      if (type(V) === 'Object') {
        return converters.object(V, opts);
      }
      return converters.DOMString(V, opts);
    };

    converters.KeyFormat = createEnumConverter('KeyFormat', [
      'raw',
      'raw-public',
      'raw-seed',
      'raw-secret',
      'raw-private',
      'pkcs8',
      'spki',
      'jwk',
    ]);

    converters.KeyUsage = createEnumConverter('KeyUsage', [
      'encrypt',
      'decrypt',
      'sign',
      'verify',
      'deriveKey',
      'deriveBits',
      'wrapKey',
      'unwrapKey',
      'encapsulateBits',
      'decapsulateBits',
      'encapsulateKey',
      'decapsulateKey',
    ]);

    converters['sequence<KeyUsage>'] = createSequenceConverter(converters.KeyUsage);

    converters.HashAlgorithmIdentifier = converters.AlgorithmIdentifier;

    function enforceRangeOptions(opts) {
      return {
        prefix: opts.prefix,
        context: opts.context,
        code: opts.code,
        enforceRange: true,
        clamp: undefined,
        allowShared: undefined,
        allowResizable: undefined,
      };
    }

    const dictAlgorithm = [
      {
        key: 'name',
        converter: converters.DOMString,
        required: true,
      },
    ];

    converters.Algorithm = createDictionaryConverter(
      'Algorithm', dictAlgorithm);

    const validators = { __proto__: null };
    const algorithmConverters = { __proto__: null };

    function createAlgorithmDictionaryConverter(name, dictionaries) {
      const members = [];
      const fullMembers = [dictAlgorithm];
      const checks = [];
      for (let i = 1; i < dictionaries.length; i++) {
        const dictionary = [];
        const sorted = ArrayPrototypeToSorted(dictionaries[i], (a, b) => (a.key < b.key ? -1 : a.key > b.key ? 1 : 0));
        for (let j = 0; j < sorted.length; j++) {
          const member = sorted[j];
          if (ObjectPrototypeHasOwnProperty(member, 'validator')) {
            ArrayPrototypePush(checks, { key: member.key, validator: member.validator });
          }
          ArrayPrototypePush(dictionary, { ...member, validator: undefined });
        }
        ArrayPrototypePush(members, dictionary);
        ArrayPrototypePush(fullMembers, dictionary);
      }
      validators[name] = (algorithm) => {
        for (let i = 0; i < checks.length; i++) {
          const check = checks[i];
          const value = algorithm[check.key];
          if (value !== undefined)
            check.validator(value, algorithm);
        }
      };
      algorithmConverters[name] = createDictionaryConverter(name, members);
      return createDictionaryConverter(name, fullMembers);
    }

    converters.BigInteger = (V, opts = kEmptyObject) => {
      return webidl.Uint8Array(V, {
        prefix: opts.prefix,
        context: opts.context,
        code: opts.code,
        allowResizable: true,
        allowShared: false,
      });
    };

    converters.BufferSource = (V, opts = kEmptyObject) => {
      return webidl.BufferSource(V, {
        prefix: opts.prefix,
        context: opts.context,
        code: opts.code,
        allowResizable: opts.allowResizable === undefined ?
          true : opts.allowResizable,
        allowShared: opts.allowShared,
      });
    };

    const dictRsaKeyGenParams = [
      {
        key: 'modulusLength',
        converter: (V, opts) =>
          converters['unsigned long'](V, enforceRangeOptions(opts)),
        validator: (modulusLength) => {
          const kRsaKeyGenMinimumModulusLength = isFips() ? 2048 : 512;
          if (modulusLength < kRsaKeyGenMinimumModulusLength) {
            throw lazyDOMException(
              `algorithm.modulusLength must be at least ${kRsaKeyGenMinimumModulusLength}`,
              'OperationError');
          }
        },
        required: true,
      },
      {
        key: 'publicExponent',
        converter: converters.BigInteger,
        validator: (publicExponent) => {
          const converted = bigIntArrayToUnsignedInt(publicExponent);

          if (converted < 3) {
            throw lazyDOMException(
              'algorithm.publicExponent must be at least 3',
              'OperationError');
          }

          if (converted % 2 === 0) {
            throw lazyDOMException(
              'algorithm.publicExponent must be odd',
              'OperationError');
          }
        },
        required: true,
      },
    ];

    converters.RsaKeyGenParams = createAlgorithmDictionaryConverter(
      'RsaKeyGenParams', [
        dictAlgorithm,
        dictRsaKeyGenParams,
      ]);

    converters.RsaHashedKeyGenParams = createAlgorithmDictionaryConverter(
      'RsaHashedKeyGenParams', [
        dictAlgorithm,
        dictRsaKeyGenParams,
        [
          {
            key: 'hash',
            converter: converters.HashAlgorithmIdentifier,
            required: true,
          },
        ],
      ]);

    converters.RsaHashedImportParams = createAlgorithmDictionaryConverter(
      'RsaHashedImportParams', [
        dictAlgorithm,
        [
          {
            key: 'hash',
            converter: converters.HashAlgorithmIdentifier,
            required: true,
          },
        ],
      ]);

    converters.NamedCurve = converters.DOMString;

    converters.EcKeyImportParams = createAlgorithmDictionaryConverter(
      'EcKeyImportParams', [
        dictAlgorithm,
        [
          {
            key: 'namedCurve',
            converter: converters.NamedCurve,
            validator: namedCurveValidator,
            required: true,
          },
        ],
      ]);

    converters.EcKeyGenParams = createAlgorithmDictionaryConverter(
      'EcKeyGenParams', [
        dictAlgorithm,
        [
          {
            key: 'namedCurve',
            converter: converters.NamedCurve,
            validator: namedCurveValidator,
            required: true,
          },
        ],
      ]);

    converters.AesKeyGenParams = createAlgorithmDictionaryConverter(
      'AesKeyGenParams', [
        dictAlgorithm,
        [
          {
            key: 'length',
            converter: (V, opts) =>
              converters['unsigned short'](V, enforceRangeOptions(opts)),
            validator: AESLengthValidator,
            required: true,
          },
        ],
      ]);

    function validateZeroLength(parameterName) {
      return (V, dict) => {
        if (getBufferSourceByteLength(V)) {
          throw lazyDOMException(
            `Non zero-length ${parameterName} is not supported.`, 'NotSupportedError');
        }
      };
    }

    function validateCShakeOutputLength(V) {
      if (V % 8 !== 0) {
        throw lazyDOMException(
          'Invalid CShakeParams outputLength',
          'NotSupportedError');
      }
    }

    const kCShakeFunctionNames = ['KMAC', 'TupleHash', 'ParallelHash'];

    function validateCShakeFunctionName(V, dict) {
      const length = getBufferSourceByteLength(V);
      if (length === 0) return;

      if (ArrayPrototypeIncludes(getHashes(), StringPrototypeToLowerCase(dict.name))) {
        const bytes = getBufferSourceBytes(V);
        for (let i = 0; i < kCShakeFunctionNames.length; i++) {
          const functionName = kCShakeFunctionNames[i];
          if (length !== functionName.length) continue;

          let j = 0;
          for (; j < length; j++) {
            if (bytes[j] !== StringPrototypeCharCodeAt(functionName, j)) break;
          }
          if (j === length) return;
        }
      }

      throw lazyDOMException(
        'Unsupported CShakeParams functionName',
        'NotSupportedError');
    }

    function validateCShakeCustomization(V, dict) {
      if (getBufferSourceByteLength(V) === 0) return;
      if (!ArrayPrototypeIncludes(getHashes(), StringPrototypeToLowerCase(dict.name)))
        throw lazyDOMException(
          'Unsupported CShakeParams customization',
          'NotSupportedError');
      validateMaxBufferLength(V, 'CShakeParams.customization', 512);
      if (TypedArrayPrototypeIncludes(getBufferSourceBytes(V), 0))
        throw lazyDOMException(
          'Unsupported CShakeParams customization',
          'NotSupportedError');
    }

    converters.RsaPssParams = createAlgorithmDictionaryConverter(
      'RsaPssParams', [
        dictAlgorithm,
        [
          {
            key: 'saltLength',
            converter: (V, opts) =>
              converters['unsigned long'](V, enforceRangeOptions(opts)),
            required: true,
          },
        ],
      ]);

    converters.RsaOaepParams = createAlgorithmDictionaryConverter(
      'RsaOaepParams', [
        dictAlgorithm,
        [
          {
            key: 'label',
            converter: converters.BufferSource,
          },
        ],
      ]);

    converters.EcdsaParams = createAlgorithmDictionaryConverter(
      'EcdsaParams', [
        dictAlgorithm,
        [
          {
            key: 'hash',
            converter: converters.HashAlgorithmIdentifier,
            required: true,
          },
        ],
      ]);

    function validateHmacKeyLength(parameterName, zeroError) {
      return (V) => {
        if (V === 0)
          throw lazyDOMException(`${parameterName} cannot be 0`, zeroError);
      };
    }

    const kHmacDictionaries = [
      ['HmacKeyGenParams', 'OperationError'],
      ['HmacImportParams', 'DataError'],
    ];
    for (let i = 0; i < kHmacDictionaries.length; i++) {
      const { 0: name, 1: zeroError } = kHmacDictionaries[i];
      converters[name] = createAlgorithmDictionaryConverter(
        name, [
          dictAlgorithm,
          [
            {
              key: 'hash',
              converter: converters.HashAlgorithmIdentifier,
              required: true,
            },
            {
              key: 'length',
              converter: (V, opts) =>
                converters['unsigned long'](V, enforceRangeOptions(opts)),
              validator: validateHmacKeyLength(`${name}.length`, zeroError),
            },
          ],
        ]);
    }

    const simpleDomStringKey = (key) => ({ key, converter: converters.DOMString });

    converters.RsaOtherPrimesInfo = createDictionaryConverter(
      'RsaOtherPrimesInfo', [
        simpleDomStringKey('r'),
        simpleDomStringKey('d'),
        simpleDomStringKey('t'),
      ]);
    converters['sequence<RsaOtherPrimesInfo>'] = createSequenceConverter(
      converters.RsaOtherPrimesInfo);

    converters.JsonWebKey = createDictionaryConverter(
      'JsonWebKey', [
        simpleDomStringKey('kty'),
        simpleDomStringKey('use'),
        {
          key: 'key_ops',
          converter: converters['sequence<DOMString>'],
        },
        simpleDomStringKey('alg'),
        {
          key: 'ext',
          converter: converters.boolean,
        },
        simpleDomStringKey('crv'),
        simpleDomStringKey('x'),
        simpleDomStringKey('y'),
        simpleDomStringKey('d'),
        simpleDomStringKey('n'),
        simpleDomStringKey('e'),
        simpleDomStringKey('p'),
        simpleDomStringKey('q'),
        simpleDomStringKey('dp'),
        simpleDomStringKey('dq'),
        simpleDomStringKey('qi'),
        {
          key: 'oth',
          converter: converters['sequence<RsaOtherPrimesInfo>'],
        },
        simpleDomStringKey('k'),
        simpleDomStringKey('pub'),
        simpleDomStringKey('priv'),
      ]);

    converters.HkdfParams = createAlgorithmDictionaryConverter(
      'HkdfParams', [
        dictAlgorithm,
        [
          {
            key: 'hash',
            converter: converters.HashAlgorithmIdentifier,
            required: true,
          },
          {
            key: 'salt',
            converter: converters.BufferSource,
            required: true,
          },
          {
            key: 'info',
            converter: converters.BufferSource,
            validator: (V, dict) => validateMaxBufferLength(V, 'algorithm.info', 1024),
            required: true,
          },
        ],
      ]);

    converters.CShakeParams = createAlgorithmDictionaryConverter(
      'CShakeParams', [
        dictAlgorithm,
        [
          {
            key: 'outputLength',
            converter: (V, opts) =>
              converters['unsigned long'](V, enforceRangeOptions(opts)),
            validator: validateCShakeOutputLength,
            required: true,
          },
          {
            key: 'functionName',
            converter: converters.BufferSource,
            validator: validateCShakeFunctionName,
          },
          {
            key: 'customization',
            converter: converters.BufferSource,
            validator: validateCShakeCustomization,
          },
        ],
      ]);

    converters.Pbkdf2Params = createAlgorithmDictionaryConverter(
      'Pbkdf2Params', [
        dictAlgorithm,
        [
          {
            key: 'salt',
            converter: converters.BufferSource,
            required: true,
          },
          {
            key: 'iterations',
            converter: (V, opts) =>
              converters['unsigned long'](V, enforceRangeOptions(opts)),
            required: true,
          },
          {
            key: 'hash',
            converter: converters.HashAlgorithmIdentifier,
            required: true,
          },
        ],
      ]);

    converters.AesDerivedKeyParams = createAlgorithmDictionaryConverter(
      'AesDerivedKeyParams', [
        dictAlgorithm,
        [
          {
            key: 'length',
            converter: (V, opts) =>
              converters['unsigned short'](V, enforceRangeOptions(opts)),
            validator: AESLengthValidator,
            required: true,
          },
        ],
      ]);

    converters.AesCbcParams = createAlgorithmDictionaryConverter(
      'AesCbcParams', [
        dictAlgorithm,
        [
          {
            key: 'iv',
            converter: converters.BufferSource,
            validator: (V, dict) => validateByteLength(V, 'algorithm.iv', 16),
            required: true,
          },
        ],
      ]);

    converters.AeadParams = createAlgorithmDictionaryConverter(
      'AeadParams', [
        dictAlgorithm,
        [
          {
            key: 'iv',
            converter: converters.BufferSource,
            validator: (V, dict) => {
              switch (StringPrototypeToLowerCase(dict.name)) {
                case 'chacha20-poly1305':
                  validateByteLength(V, 'algorithm.iv', 12);
                  break;
                case 'aes-gcm':
                  validateMaxBufferLength(V, 'algorithm.iv');
                  break;
                case 'aes-ocb':
                  if (getBufferSourceByteLength(V) > 15) {
                    throw lazyDOMException(
                      'AES-OCB algorithm.iv must be no more than 15 bytes',
                      'OperationError');
                  }
                  break;
              }
            },
            required: true,
          },
          {
            key: 'additionalData',
            converter: converters.BufferSource,
            validator: (V, dict) => validateMaxBufferLength(V, 'algorithm.additionalData'),
          },
          {
            key: 'tagLength',
            converter: (V, opts) =>
              converters.octet(V, enforceRangeOptions(opts)),
            validator: (V, dict) => {
              switch (StringPrototypeToLowerCase(dict.name)) {
                case 'chacha20-poly1305':
                  if (V !== 128) {
                    throw lazyDOMException(
                      `${V} is not a valid ChaCha20-Poly1305 tag length`,
                      'OperationError');
                  }
                  break;
                case 'aes-gcm':
                  if (!ArrayPrototypeIncludes([32, 64, 96, 104, 112, 120, 128], V)) {
                    throw lazyDOMException(
                      `${V} is not a valid AES-GCM tag length`,
                      'OperationError');
                  }
                  break;
                case 'aes-ocb':
                  if (!ArrayPrototypeIncludes([64, 96, 128], V)) {
                    throw lazyDOMException(
                      `${V} is not a valid AES-OCB tag length`,
                      'OperationError');
                  }
                  break;
              }
            },
          },
        ],
      ]);

    converters.AesCtrParams = createAlgorithmDictionaryConverter(
      'AesCtrParams', [
        dictAlgorithm,
        [
          {
            key: 'counter',
            converter: converters.BufferSource,
            validator: (V, dict) => validateByteLength(V, 'algorithm.counter', 16),
            required: true,
          },
          {
            key: 'length',
            converter: (V, opts) =>
              converters.octet(V, enforceRangeOptions(opts)),
            validator: (V, dict) => {
              if (V === 0 || V > 128)
                throw lazyDOMException(
                  'AES-CTR algorithm.length must be between 1 and 128',
                  'OperationError');
            },
            required: true,
          },
        ],
      ]);

    converters.CryptoKey = createInterfaceConverter(
      'CryptoKey', isCryptoKey);

    converters.EcdhKeyDeriveParams = createAlgorithmDictionaryConverter(
      'EcdhKeyDeriveParams', [
        dictAlgorithm,
        [
          {
            key: 'public',
            converter: converters.CryptoKey,
            validator: (V, dict) => {
              if (getCryptoKeyType(V) !== 'public')
                throw lazyDOMException(
                  'algorithm.public must be a public key', 'InvalidAccessError');

              if (StringPrototypeToLowerCase(getCryptoKeyAlgorithm(V).name) !== StringPrototypeToLowerCase(dict.name))
                throw lazyDOMException(
                  'key algorithm mismatch',
                  'InvalidAccessError');
            },
            required: true,
          },
        ],
      ]);

    converters.ContextParams = createAlgorithmDictionaryConverter(
      'ContextParams', [
        dictAlgorithm,
        [
          {
            key: 'context',
            converter: converters.BufferSource,
            validator(V, dict) {
              const validateLength = (V) =>
                validateMaxBufferLength(V, 'ContextParams.context', 255);

              if (process.features.openssl_is_boringssl) {
                this.validator = validateLength;
              } else {
                let { 0: major, 1: minor } =
                  StringPrototypeSplit(process.versions.openssl, '.');
                major = NumberParseInt(major, 10);
                minor = NumberParseInt(minor, 10);
                if (major > 3 || (major === 3 && minor >= 2)) {
                  this.validator = validateLength;
                } else {
                  const validateEmpty = validateZeroLength('ContextParams.context');
                  this.validator = (V, dict) => {
                    validateLength(V);
                    validateEmpty(V, dict);
                  };
                }
              }
              this.validator(V, dict);
            },
          },
        ],
      ]);

    converters.Argon2Params = createAlgorithmDictionaryConverter(
      'Argon2Params', [
        dictAlgorithm,
        [
          {
            key: 'nonce',
            converter: converters.BufferSource,
            validator: (V) => {
              if (getBufferSourceByteLength(V) < 8) {
                throw lazyDOMException('nonce must be at least 8 bytes', 'OperationError');
              }
            },
            required: true,
          },
          {
            key: 'parallelism',
            converter: (V, opts) =>
              converters['unsigned long'](V, enforceRangeOptions(opts)),
            validator: (V, dict) => {
              if (V === 0 || V > MathPow(2, 24) - 1) {
                throw lazyDOMException(
                  'parallelism must be > 0 and <= 16777215',
                  'OperationError');
              }
            },
            required: true,
          },
          {
            key: 'memory',
            converter: (V, opts) =>
              converters['unsigned long'](V, enforceRangeOptions(opts)),
            validator: (V, dict) => {
              if (V < 8 * dict.parallelism) {
                throw lazyDOMException(
                  'memory must be at least 8 times the degree of parallelism',
                  'OperationError');
              }
            },
            required: true,
          },
          {
            key: 'passes',
            converter: (V, opts) =>
              converters['unsigned long'](V, enforceRangeOptions(opts)),
            validator: (V) => {
              if (V === 0) {
                throw lazyDOMException('passes must be > 0', 'OperationError');
              }
            },
            required: true,
          },
          {
            key: 'version',
            converter: (V, opts) =>
              converters.octet(V, enforceRangeOptions(opts)),
            validator: (V, dict) => {
              if (V !== 0x13) {
                throw lazyDOMException(
                  `${V} is not a valid Argon2 version`,
                  'OperationError');
              }
            },
          },
          {
            key: 'secretValue',
            converter: converters.BufferSource,
          },
          {
            key: 'associatedData',
            converter: converters.BufferSource,
          },
        ],
      ]);

    const kKmacDictionaries = ['KmacKeyGenParams', 'KmacImportParams'];
    for (let i = 0; i < kKmacDictionaries.length; i++) {
      const name = kKmacDictionaries[i];
      converters[name] = createAlgorithmDictionaryConverter(
        name, [
          dictAlgorithm,
          [
            {
              key: 'length',
              converter: (V, opts) =>
                converters['unsigned long'](V, enforceRangeOptions(opts)),
              validator: validateKmacKeyLength,
            },
          ],
        ]);
    }

    converters.KmacParams = createAlgorithmDictionaryConverter(
      'KmacParams', [
        dictAlgorithm,
        [
          {
            key: 'outputLength',
            converter: (V, opts) =>
              converters['unsigned long'](V, enforceRangeOptions(opts)),
            validator: (V) => {
              if (V % 8 !== 0 || (V === 0 && isFips()))
                throw lazyDOMException(
                  'Invalid KmacParams outputLength',
                  'NotSupportedError');
            },
            required: true,
          },
          {
            key: 'customization',
            converter: converters.BufferSource,
          },
        ],
      ]);

    converters.KangarooTwelveParams = createAlgorithmDictionaryConverter(
      'KangarooTwelveParams', [
        dictAlgorithm,
        [
          {
            key: 'outputLength',
            converter: (V, opts) =>
              converters['unsigned long'](V, enforceRangeOptions(opts)),
            validator: (V, opts) => {
              if (V === 0 || V % 8)
                throw lazyDOMException('Invalid KangarooTwelveParams outputLength', 'OperationError');
            },
            required: true,
          },
          {
            key: 'customization',
            converter: converters.BufferSource,
            validator: (V, opts) => validateMaxBufferLength(V, 'KangarooTwelveParams.customization', 512),
          },
        ],
      ]);

    converters.TurboShakeParams = createAlgorithmDictionaryConverter(
      'TurboShakeParams', [
        dictAlgorithm,
        [
          {
            key: 'outputLength',
            converter: (V, opts) =>
              converters['unsigned long'](V, enforceRangeOptions(opts)),
            validator: (V, opts) => {
              if (V === 0 || V % 8)
                throw lazyDOMException('Invalid TurboShakeParams outputLength', 'OperationError');
            },
            required: true,
          },
          {
            key: 'domainSeparation',
            converter: (V, opts) =>
              converters.octet(V, enforceRangeOptions(opts)),
            validator: (V) => {
              if (V < 0x01 || V > 0x7F) {
                throw lazyDOMException(
                  'TurboShakeParams.domainSeparation must be in range 0x01-0x7f',
                  'OperationError');
              }
            },
          },
        ],
      ]);

    module.exports = {

      algorithmConverters: ObjectSetPrototypeOf({ ...algorithmConverters }, null),
      converters,
      requiredArguments,
      validators: ObjectSetPrototypeOf({ ...validators }, null),
    };
  },

  "internal/crypto/aes": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      AESCipherJob,
      kCryptoJobWebCrypto,
      kKeyVariantAES_CTR_128,
      kKeyVariantAES_CBC_128,
      kKeyVariantAES_GCM_128,
      kKeyVariantAES_KW_128,
      kKeyVariantAES_OCB_128,
      kKeyVariantAES_CTR_192,
      kKeyVariantAES_CBC_192,
      kKeyVariantAES_GCM_192,
      kKeyVariantAES_KW_192,
      kKeyVariantAES_OCB_192,
      kKeyVariantAES_CTR_256,
      kKeyVariantAES_CBC_256,
      kKeyVariantAES_GCM_256,
      kKeyVariantAES_KW_256,
      kKeyVariantAES_OCB_256,
      SecretKeyGenJob,
    } = internalBinding('crypto');

    const {
      getUsagesMask,
      jobPromise,
      getBufferSourceByteLength,
      validateAlgorithm,
    } = require('internal/crypto/util');

    const {
      lazyDOMException,
    } = require('internal/util');

    const {
      InternalCryptoKey,
      getCryptoKeyAlgorithm,
      getCryptoKeyHandle,
    } = require('internal/crypto/keys');

    const {
      importJwkSecretKey,
      importSecretKey,
      validateJwk,
      validateKeyUsages,
      validateUsagesNotEmpty,
    } = require('internal/crypto/webcrypto_util');

    const kCipherUsages = ['encrypt', 'decrypt', 'wrapKey', 'unwrapKey'];
    const kWrapUsages = ['wrapKey', 'unwrapKey'];

    const kUsages = {
      '__proto__': null,
      'AES-CBC': kCipherUsages,
      'AES-CTR': kCipherUsages,
      'AES-GCM': kCipherUsages,
      'AES-KW': kWrapUsages,
      'AES-OCB': kCipherUsages,
    };

    function getAlgorithmName(name, length) {
      switch (name) {
        case 'AES-CBC': return `A${length}CBC`;
        case 'AES-CTR': return `A${length}CTR`;
        case 'AES-GCM': return `A${length}GCM`;
        case 'AES-KW': return `A${length}KW`;
        case 'AES-OCB': return `A${length}OCB`;
      }
    }

    function validateKeyLength(length) {
      if (length !== 128 && length !== 192 && length !== 256)
        throw lazyDOMException('Invalid key length', 'DataError');
    }

    function getVariant(name, length) {
      switch (name) {
        case 'AES-CBC':
          switch (length) {
            case 128: return kKeyVariantAES_CBC_128;
            case 192: return kKeyVariantAES_CBC_192;
            case 256: return kKeyVariantAES_CBC_256;
          }
          break;
        case 'AES-CTR':
          switch (length) {
            case 128: return kKeyVariantAES_CTR_128;
            case 192: return kKeyVariantAES_CTR_192;
            case 256: return kKeyVariantAES_CTR_256;
          }
          break;
        case 'AES-GCM':
          switch (length) {
            case 128: return kKeyVariantAES_GCM_128;
            case 192: return kKeyVariantAES_GCM_192;
            case 256: return kKeyVariantAES_GCM_256;
          }
          break;
        case 'AES-KW':
          switch (length) {
            case 128: return kKeyVariantAES_KW_128;
            case 192: return kKeyVariantAES_KW_192;
            case 256: return kKeyVariantAES_KW_256;
          }
          break;
        case 'AES-OCB':
          switch (length) {
            case 128: return kKeyVariantAES_OCB_128;
            case 192: return kKeyVariantAES_OCB_192;
            case 256: return kKeyVariantAES_OCB_256;
          }
          break;
      }
    }

    function asyncAesCtrCipher(mode, key, data, algorithm) {
      return jobPromise(() => new AESCipherJob(
        kCryptoJobWebCrypto,
        mode,
        getCryptoKeyHandle(key),
        data,
        getVariant('AES-CTR', getCryptoKeyAlgorithm(key).length),
        algorithm.counter,
        algorithm.length));
    }

    function asyncAesCbcCipher(mode, key, data, algorithm) {
      return jobPromise(() => new AESCipherJob(
        kCryptoJobWebCrypto,
        mode,
        getCryptoKeyHandle(key),
        data,
        getVariant('AES-CBC', getCryptoKeyAlgorithm(key).length),
        algorithm.iv));
    }

    function asyncAesKwCipher(mode, key, data) {
      return jobPromise(() => new AESCipherJob(
        kCryptoJobWebCrypto,
        mode,
        getCryptoKeyHandle(key),
        data,
        getVariant('AES-KW', getCryptoKeyAlgorithm(key).length)));
    }

    function asyncAesGcmCipher(mode, key, data, algorithm) {
      const { tagLength = 128 } = algorithm;
      const tagByteLength = tagLength / 8;

      return jobPromise(() => new AESCipherJob(
        kCryptoJobWebCrypto,
        mode,
        getCryptoKeyHandle(key),
        data,
        getVariant('AES-GCM', getCryptoKeyAlgorithm(key).length),
        algorithm.iv,
        tagByteLength,
        algorithm.additionalData));
    }

    function asyncAesOcbCipher(mode, key, data, algorithm) {
      const { tagLength = 128 } = algorithm;
      const tagByteLength = tagLength / 8;

      return jobPromise(() => new AESCipherJob(
        kCryptoJobWebCrypto,
        mode,
        getCryptoKeyHandle(key),
        data,
        getVariant('AES-OCB', getCryptoKeyAlgorithm(key).length),
        algorithm.iv,
        tagByteLength,
        algorithm.additionalData));
    }

    function aesCipher(mode, key, data, algorithm) {
      validateAlgorithm(algorithm, 'encrypt');
      switch (algorithm.name) {
        case 'AES-CTR': return asyncAesCtrCipher(mode, key, data, algorithm);
        case 'AES-CBC': return asyncAesCbcCipher(mode, key, data, algorithm);
        case 'AES-GCM': return asyncAesGcmCipher(mode, key, data, algorithm);
        case 'AES-OCB': return asyncAesOcbCipher(mode, key, data, algorithm);
        case 'AES-KW': return asyncAesKwCipher(mode, key, data);
      }
    }

    function aesGenerateKey(algorithm, extractable, usages) {
      const { name, length } = algorithm;

      const usagesSet = validateKeyUsages(usages, kUsages[name], name);
      validateAlgorithm(algorithm, 'generateKey');
      validateUsagesNotEmpty(usagesSet);

      return jobPromise(() => new SecretKeyGenJob(
        kCryptoJobWebCrypto,
        length,
        { name, length },
        getUsagesMask(usagesSet),
        extractable));
    }

    function aesImportKey(
      algorithm,
      format,
      keyData,
      extractable,
      usages) {
      const { name } = algorithm;
      const usagesSet = validateKeyUsages(usages, kUsages[name], name);

      let handle;
      let length;
      switch (format) {
        case 'KeyObjectHandle': {
          length = keyData.getSymmetricKeySize() * 8;
          validateKeyLength(length);
          handle = keyData;
          break;
        }
        case 'raw-secret':
        case 'raw': {
          if (format === 'raw' && name === 'AES-OCB') {
            return undefined;
          }
          length = getBufferSourceByteLength(keyData) * 8;
          validateKeyLength(length);
          handle = importSecretKey(keyData);
          break;
        }
        case 'jwk': {
          validateJwk(keyData, 'oct', extractable, usagesSet, 'enc');
          handle = importJwkSecretKey(keyData);
          length = handle.getSymmetricKeySize() * 8;
          validateKeyLength(length);
          if (keyData.alg !== undefined) {
            if (keyData.alg !== getAlgorithmName(algorithm.name, length))
              throw lazyDOMException(
                'JWK "alg" does not match the requested algorithm',
                'DataError');
          }
          break;
        }
        default:
          return undefined;
      }

      return new InternalCryptoKey(
        handle,
        { name, length },
        getUsagesMask(usagesSet),
        extractable);
    }

    module.exports = {
      aesCipher,
      aesGenerateKey,
      aesImportKey,
      getAlgorithmName,
    };
  },

  "internal/crypto/cfrg": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      StringPrototypeToLowerCase,
      TypedArrayPrototypeGetBuffer,
    } = primordials;

    const {
      SignJob,
      kCryptoJobWebCrypto,
      kKeyFormatDER,
      kKeyFormatRawPublic,
      kKeyTypePublic,
      kSignJobModeSign,
      kSignJobModeVerify,
      kWebCryptoKeyFormatPKCS8,
      kWebCryptoKeyFormatRaw,
      kWebCryptoKeyFormatSPKI,
      NamedKeyPairGenJob,
    } = internalBinding('crypto');

    const {
      getUsagesMask,
      jobPromise,
      toUsagesSet,
      validateAlgorithm,
    } = require('internal/crypto/util');

    const {
      lazyDOMException,
    } = require('internal/util');

    const {
      getCryptoKeyHandle,
      getCryptoKeyType,
      InternalCryptoKey,
    } = require('internal/crypto/keys');

    const {
      createKeyUsages,
      getKeyPairUsages,
      importDerKey,
      importJwkKey,
      importRawKey,
      validateJwk,
      validateKeyUsages,
      validateUsagesNotEmpty,
      verifyAcceptableKeyUse,
    } = require('internal/crypto/webcrypto_util');

    const kDeriveUsages = createKeyUsages([], ['deriveKey', 'deriveBits']);

    const kSignVerifyUsages = createKeyUsages(['verify'], ['sign']);

    const kUsages = {
      '__proto__': null,
      'X25519': kDeriveUsages,
      'X448': kDeriveUsages,
      'Ed25519': kSignVerifyUsages,
      'Ed448': kSignVerifyUsages,
    };

    function cfrgGenerateKey(algorithm, extractable, usages) {
      const { name } = algorithm;
      const allowedUsages = kUsages[name];
      const usagesSet = validateKeyUsages(usages, allowedUsages.keygen, name);

      const keyAlgorithm = { name };
      const keyUsages = getKeyPairUsages(usagesSet, allowedUsages);
      validateUsagesNotEmpty(keyUsages.private);

      return jobPromise(() => new NamedKeyPairGenJob(
        kCryptoJobWebCrypto,
        name,
        keyAlgorithm,
        getUsagesMask(keyUsages.public),
        getUsagesMask(keyUsages.private),
        extractable));
    }

    function cfrgExportKey(key, format) {
      try {
        switch (format) {
          case kWebCryptoKeyFormatRaw: {
            const handle = getCryptoKeyHandle(key);
            return TypedArrayPrototypeGetBuffer(
              getCryptoKeyType(key) === 'private' ? handle.rawPrivateKey() : handle.rawPublicKey());
          }
          case kWebCryptoKeyFormatSPKI: {
            return TypedArrayPrototypeGetBuffer(
              getCryptoKeyHandle(key).export(kKeyFormatDER, kWebCryptoKeyFormatSPKI));
          }
          case kWebCryptoKeyFormatPKCS8: {
            return TypedArrayPrototypeGetBuffer(
              getCryptoKeyHandle(key).export(kKeyFormatDER, kWebCryptoKeyFormatPKCS8, null, null));
          }
          default:
            return undefined;
        }
      } catch (err) {
        throw lazyDOMException(
          'The operation failed for an operation-specific reason',
          { name: 'OperationError', cause: err });
      }
    }

    function cfrgImportKey(
      format,
      keyData,
      algorithm,
      extractable,
      usages) {

      const { name } = algorithm;
      let handle;
      const allowedUsages = kUsages[name];
      const usagesSet = toUsagesSet(usages);
      switch (format) {
        case 'KeyObjectHandle':
          verifyAcceptableKeyUse(
            name,
            usagesSet,
            keyData.getKeyType() === kKeyTypePublic ?
              allowedUsages.public :
              allowedUsages.private);
          handle = keyData;
          break;
        case 'spki': {
          verifyAcceptableKeyUse(name, usagesSet, allowedUsages.public);
          handle = importDerKey(keyData, true);
          break;
        }
        case 'pkcs8': {
          verifyAcceptableKeyUse(name, usagesSet, allowedUsages.private);
          handle = importDerKey(keyData, false);
          break;
        }
        case 'jwk': {
          const isPublic = keyData.d === undefined;
          verifyAcceptableKeyUse(
            name,
            usagesSet,
            isPublic ? allowedUsages.public : allowedUsages.private);

          const expectedUse = (name === 'X25519' || name === 'X448') ? 'enc' : 'sig';
          validateJwk(keyData, 'OKP', extractable, usagesSet, expectedUse);

          if (keyData.crv !== name)
            throw lazyDOMException(
              'JWK "crv" Parameter and algorithm name mismatch', 'DataError');

          if (keyData.alg !== undefined && (name === 'Ed25519' || name === 'Ed448')) {
            if (keyData.alg !== name && keyData.alg !== 'EdDSA')
              throw lazyDOMException(
                'JWK "alg" does not match the requested algorithm', 'DataError');
          }

          handle = importJwkKey(isPublic, keyData);
          break;
        }
        case 'raw': {
          verifyAcceptableKeyUse(name, usagesSet, allowedUsages.public);
          handle = importRawKey(true, keyData, kKeyFormatRawPublic, StringPrototypeToLowerCase(name));
          break;
        }
        default:
          return undefined;
      }

      if (handle.getAsymmetricKeyType() !== StringPrototypeToLowerCase(name)) {
        throw lazyDOMException('Invalid key type', 'DataError');
      }

      return new InternalCryptoKey(
        handle,
        { name },
        getUsagesMask(usagesSet),
        extractable);
    }

    function eddsaSignVerify(key, data, algorithm, signature) {
      const mode = signature === undefined ? kSignJobModeSign : kSignJobModeVerify;
      const type = mode === kSignJobModeSign ? 'private' : 'public';

      if (getCryptoKeyType(key) !== type)
        throw lazyDOMException(`Key must be a ${type} key`, 'InvalidAccessError');

      validateAlgorithm(algorithm, mode === kSignJobModeSign ? 'sign' : 'verify');

      return jobPromise(() => new SignJob(
        kCryptoJobWebCrypto,
        mode,
        getCryptoKeyHandle(key),
        undefined,
        undefined,
        undefined,
        undefined,
        data,
        undefined,
        undefined,
        undefined,
        undefined,
        algorithm.name === 'Ed448' ? algorithm.context : undefined,
        signature));
    }

    module.exports = {
      cfrgExportKey,
      cfrgImportKey,
      cfrgGenerateKey,
      eddsaSignVerify,
    };
  },

  "internal/crypto/chacha20_poly1305": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ChaCha20Poly1305CipherJob,
      SecretKeyGenJob,
      kCryptoJobWebCrypto,
    } = internalBinding('crypto');

    const {
      getUsagesMask,
      jobPromise,
      validateAlgorithm,
    } = require('internal/crypto/util');

    const {
      lazyDOMException,
    } = require('internal/util');

    const {
      InternalCryptoKey,
      getCryptoKeyHandle,
    } = require('internal/crypto/keys');

    const {
      importJwkSecretKey,
      importSecretKey,
      validateJwk,
      validateKeyUsages,
      validateUsagesNotEmpty,
    } = require('internal/crypto/webcrypto_util');

    const kUsages = ['encrypt', 'decrypt', 'wrapKey', 'unwrapKey'];

    function validateKeyLength(length) {
      if (length !== 256)
        throw lazyDOMException('Invalid key length', 'DataError');
    }

    function c20pCipher(mode, key, data, algorithm) {
      validateAlgorithm(algorithm, 'encrypt');
      return jobPromise(() => new ChaCha20Poly1305CipherJob(
        kCryptoJobWebCrypto,
        mode,
        getCryptoKeyHandle(key),
        data,
        algorithm.iv,
        algorithm.additionalData));
    }

    function c20pGenerateKey(algorithm, extractable, usages) {
      const { name } = algorithm;

      const usagesSet = validateUsagesNotEmpty(
        validateKeyUsages(usages, kUsages, name));

      return jobPromise(() => new SecretKeyGenJob(
        kCryptoJobWebCrypto,
        256,
        { name },
        getUsagesMask(usagesSet),
        extractable));
    }

    function c20pImportKey(
      algorithm,
      format,
      keyData,
      extractable,
      usages) {
      const { name } = algorithm;

      const usagesSet = validateKeyUsages(
        usages, kUsages, name);

      let handle;
      switch (format) {
        case 'KeyObjectHandle': {
          handle = keyData;
          break;
        }
        case 'raw-secret': {
          handle = importSecretKey(keyData);
          break;
        }
        case 'jwk': {
          validateJwk(keyData, 'oct', extractable, usagesSet, 'enc');

          handle = importJwkSecretKey(keyData);

          if (keyData.alg !== undefined && keyData.alg !== 'C20P') {
            throw lazyDOMException(
              'JWK "alg" does not match the requested algorithm',
              'DataError');
          }

          break;
        }
        default:
          return undefined;
      }

      validateKeyLength(handle.getSymmetricKeySize() * 8);

      return new InternalCryptoKey(
        handle,
        { name },
        getUsagesMask(usagesSet),
        extractable);
    }

    module.exports = {
      c20pCipher,
      c20pGenerateKey,
      c20pImportKey,
    };
  },

  "internal/crypto/ec": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      TypedArrayPrototypeGetBuffer,
      TypedArrayPrototypeGetByteLength,
    } = primordials;

    const {
      EcKeyPairGenJob,
      KeyObjectHandle,
      SignJob,
      kCryptoJobWebCrypto,
      kKeyFormatDER,
      kKeyFormatRawPublic,
      kKeyTypePublic,
      kSignJobModeSign,
      kSignJobModeVerify,
      kSigEncP1363,
      kWebCryptoKeyFormatPKCS8,
      kWebCryptoKeyFormatRaw,
      kWebCryptoKeyFormatSPKI,
    } = internalBinding('crypto');

    const {
      crypto: {
        POINT_CONVERSION_UNCOMPRESSED,
      },
    } = internalBinding('constants');

    const {
      getUsagesMask,
      jobPromise,
      normalizeHashName,
      validateAlgorithm,
      kNamedCurveAliases,
      toUsagesSet,
    } = require('internal/crypto/util');

    const {
      lazyDOMException,
    } = require('internal/util');

    const {
      InternalCryptoKey,
      getCryptoKeyAlgorithm,
      getCryptoKeyHandle,
      getCryptoKeyType,
    } = require('internal/crypto/keys');

    const {
      createKeyUsages,
      getKeyPairUsages,
      importDerKey,
      importJwkKey,
      importRawKey,
      validateJwk,
      validateKeyUsages,
      validateUsagesNotEmpty,
      verifyAcceptableKeyUse,
    } = require('internal/crypto/webcrypto_util');

    const kDeriveUsages = createKeyUsages([], ['deriveKey', 'deriveBits']);

    const kSignVerifyUsages = createKeyUsages(['verify'], ['sign']);

    const kUsages = {
      '__proto__': null,
      'ECDH': kDeriveUsages,
      'ECDSA': kSignVerifyUsages,
    };

    function ecGenerateKey(algorithm, extractable, usages) {
      const { name, namedCurve } = algorithm;
      const allowedUsages = kUsages[name];
      const usagesSet = validateKeyUsages(usages, allowedUsages.keygen, name);
      validateAlgorithm(algorithm, 'generateKey');

      const keyAlgorithm = { name, namedCurve };
      const keyUsages = getKeyPairUsages(usagesSet, allowedUsages);
      validateUsagesNotEmpty(keyUsages.private);

      return jobPromise(() => new EcKeyPairGenJob(
        kCryptoJobWebCrypto,
        namedCurve,
        undefined,
        keyAlgorithm,
        getUsagesMask(keyUsages.public),
        getUsagesMask(keyUsages.private),
        extractable));
    }

    function ecExportKey(key, format) {
      try {
        const handle = getCryptoKeyHandle(key);
        switch (format) {
          case kWebCryptoKeyFormatRaw: {
            return TypedArrayPrototypeGetBuffer(
              handle.exportECPublicRaw(POINT_CONVERSION_UNCOMPRESSED));
          }
          case kWebCryptoKeyFormatSPKI: {
            let spki = handle.export(kKeyFormatDER, kWebCryptoKeyFormatSPKI);

            const { namedCurve } = getCryptoKeyAlgorithm(key);
            if (TypedArrayPrototypeGetByteLength(spki) !== {
              '__proto__': null, 'P-256': 91, 'P-384': 120, 'P-521': 158,
            }[namedCurve]) {
              const raw = handle.exportECPublicRaw(POINT_CONVERSION_UNCOMPRESSED);
              const tmp = new KeyObjectHandle();
              tmp.init(kKeyTypePublic, raw, kKeyFormatRawPublic,
                       'ec', null, namedCurve);
              spki = tmp.export(kKeyFormatDER, kWebCryptoKeyFormatSPKI);
            }
            return TypedArrayPrototypeGetBuffer(spki);
          }
          case kWebCryptoKeyFormatPKCS8: {
            return TypedArrayPrototypeGetBuffer(
              handle.exportECPrivatePkcs8());
          }
          default:
            return undefined;
        }
      } catch (err) {
        throw lazyDOMException(
          'The operation failed for an operation-specific reason',
          { name: 'OperationError', cause: err });
      }
    }

    function ecImportKey(
      format,
      keyData,
      algorithm,
      extractable,
      usages,
    ) {
      const { name, namedCurve } = algorithm;
      validateAlgorithm(algorithm, 'importKey');

      let handle;
      const allowedUsages = kUsages[name];
      const usagesSet = toUsagesSet(usages);
      switch (format) {
        case 'KeyObjectHandle':
          verifyAcceptableKeyUse(
            name,
            usagesSet,
            keyData.getKeyType() === kKeyTypePublic ?
              allowedUsages.public :
              allowedUsages.private);
          handle = keyData;
          break;
        case 'spki': {
          verifyAcceptableKeyUse(name, usagesSet, allowedUsages.public);
          handle = importDerKey(keyData, true);
          break;
        }
        case 'pkcs8': {
          verifyAcceptableKeyUse(name, usagesSet, allowedUsages.private);
          handle = importDerKey(keyData, false);
          break;
        }
        case 'jwk': {
          const isPublic = keyData.d === undefined;
          verifyAcceptableKeyUse(
            name,
            usagesSet,
            isPublic ? allowedUsages.public : allowedUsages.private);

          const expectedUse = name === 'ECDH' ? 'enc' : 'sig';
          validateJwk(keyData, 'EC', extractable, usagesSet, expectedUse);

          if (keyData.crv !== namedCurve)
            throw lazyDOMException(
              'JWK "crv" does not match the requested algorithm',
              'DataError');

          if (algorithm.name === 'ECDSA' && keyData.alg !== undefined) {
            let algNamedCurve;
            switch (keyData.alg) {
              case 'ES256': algNamedCurve = 'P-256'; break;
              case 'ES384': algNamedCurve = 'P-384'; break;
              case 'ES512': algNamedCurve = 'P-521'; break;
            }
            if (algNamedCurve !== namedCurve)
              throw lazyDOMException(
                'JWK "alg" does not match the requested algorithm',
                'DataError');
          }

          handle = importJwkKey(isPublic, keyData);
          break;
        }
        case 'raw': {
          verifyAcceptableKeyUse(name, usagesSet, allowedUsages.public);
          handle = importRawKey(true, keyData, kKeyFormatRawPublic, 'ec', namedCurve);
          break;
        }
        default:
          return undefined;
      }

      switch (algorithm.name) {
        case 'ECDSA':

        case 'ECDH':
          if (handle.getAsymmetricKeyType() !== 'ec')
            throw lazyDOMException('Invalid key type', 'DataError');
          break;
      }

      if (!handle.checkEcKeyData()) {
        throw lazyDOMException('Invalid keyData', 'DataError');
      }

      if (kNamedCurveAliases[namedCurve] !==
          handle.keyDetail({ __proto__: null }).namedCurve)
        throw lazyDOMException('Named curve mismatch', 'DataError');

      return new InternalCryptoKey(
        handle,
        { name, namedCurve },
        getUsagesMask(usagesSet),
        extractable);
    }

    function ecdsaSignVerify(key, data, { name, hash }, signature) {
      const mode = signature === undefined ? kSignJobModeSign : kSignJobModeVerify;
      const type = mode === kSignJobModeSign ? 'private' : 'public';

      if (getCryptoKeyType(key) !== type)
        throw lazyDOMException(`Key must be a ${type} key`, 'InvalidAccessError');

      return jobPromise(() => new SignJob(
        kCryptoJobWebCrypto,
        mode,
        getCryptoKeyHandle(key),
        undefined,
        undefined,
        undefined,
        undefined,
        data,
        normalizeHashName(hash.name),
        undefined,
        undefined,
        kSigEncP1363,
        undefined,
        signature));
    }

    module.exports = {
      ecExportKey,
      ecImportKey,
      ecGenerateKey,
      ecdsaSignVerify,
    };
  },

  "internal/crypto/kem_hybrids": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      BigInt,
      PromiseWithResolvers,
      SafeSet,
      StringPrototypeToLowerCase,
      TypedArrayOf,
      TypedArrayPrototypeGetBuffer,
      TypedArrayPrototypeGetByteLength,
      TypedArrayPrototypeGetByteOffset,
      TypedArrayPrototypeGetLength,
      TypedArrayPrototypeSet,
      Uint8Array,
    } = primordials;

    const { Buffer } = require('buffer');

    const {
      getCryptoKeyExtractable,
      getCryptoKeyAlgorithm,
      getCryptoKeyHandle,
      getCryptoKeySeedData,
      getCryptoKeySecondaryHandle,
      getCryptoKeyType,
      getCryptoKeyUsagesMask,
      InternalCryptoKey,
    } = require('internal/crypto/keys');

    const {
      DHBitsJob,
      KEMDecapsulateJob,
      KEMEncapsulateJob,
      KeyObjectHandle,
      kCryptoJobWebCrypto,
      kKeyFormatRawPrivate,
      kKeyFormatRawPublic,
      kKeyFormatRawSeed,
      kKeyTypePrivate,
      kKeyTypePublic,
      timingSafeEqual,
    } = internalBinding('crypto');

    const {
      crypto: {
        POINT_CONVERSION_UNCOMPRESSED,
      },
    } = internalBinding('constants');

    const {
      getBufferSourceBytes,
      getUsagesMask,
      getUsagesFromMask,
      jobPromise,
      jobPromiseThen,
      resolveWebCryptoResult,
    } = require('internal/crypto/util');

    const {
      lazyDOMException,
      setOwnProperty,
    } = require('internal/util');

    const {
      hash,
    } = require('internal/crypto/hash');

    const {
      randomBytes,
    } = require('internal/crypto/random');

    const {
      createKeyUsages,
      getKeyPairUsages,
      validateJwk,
      validateKeyUsages,
      validateUsagesNotEmpty,
      verifyAcceptableKeyUse,
    } = require('internal/crypto/webcrypto_util');

    const kKemPqSeedLength = 64;
    const kSeedLength = 32;
    const kX25519KeyLength = 32;
    const kP256KeyLength = 32;
    const kP384KeyLength = 48;
    const kEcPointPrefixLength = 1;
    const kEcUncompressedPointPrefix = 0x04;
    const kKemPq768EncapsulationKeyLength = 1184;
    const kKemPq768CiphertextLength = 1088;
    const kKemPq1024EncapsulationKeyLength = 1568;
    const kKemPq1024CiphertextLength = 1568;
    const kKemPq768KeyType = 'ml-kem-768';
    const kKemPq1024KeyType = 'ml-kem-1024';
    const kX25519Name = 'X25519';
    const kEcdhName = 'ECDH';
    const kEcKeyType = 'ec';
    const kP256Name = 'P-256';
    const kP384Name = 'P-384';

    const kP256Order = 0xffffffff00000000ffffffffffffffffbce6faada7179e84f3b9cac2fc632551n;
    const kP384Order = 0xffffffffffffffffffffffffffffffffffffffffffffffffc7634d81f4372ddf581a0db248b0a77aecec196accc52973n;

    const kEncapsulationUsages = ['encapsulateKey', 'encapsulateBits'];
    const kDecapsulationUsages = ['decapsulateKey', 'decapsulateBits'];
    const kUsages = createKeyUsages(kEncapsulationUsages, kDecapsulationUsages);

    function getByteView(data, start, end = TypedArrayPrototypeGetByteLength(data)) {
      return new Uint8Array(TypedArrayPrototypeGetBuffer(data),
                            TypedArrayPrototypeGetByteOffset(data) + start,
                            end - start);
    }

    function withHybridLengths(config) {
      return {
        __proto__: null,
        ...config,
        encapsulationKeyLength:
          config.kemPqEncapsulationKeyLength + config.groupElementLength,
        ciphertextLength:
          config.kemPqCiphertextLength + config.groupElementLength,
      };
    }

    const kAlgorithms = {
      '__proto__': null,
      'MLKEM768-P256': withHybridLengths({
        name: 'MLKEM768-P256',
        kemPqKeyType: kKemPq768KeyType,
        kemPqEncapsulationKeyLength: kKemPq768EncapsulationKeyLength,
        kemPqCiphertextLength: kKemPq768CiphertextLength,
        groupName: kEcdhName,
        groupKeyType: kEcKeyType,
        namedCurve: kP256Name,
        groupElementLength: kEcPointPrefixLength + 2 * kP256KeyLength,
        groupScalarLength: kP256KeyLength,
        groupSeedLength: 4 * kP256KeyLength,
        groupOrder: kP256Order,
        label: TypedArrayOf(
          Uint8Array,
          0x4d, 0x4c, 0x4b, 0x45, 0x4d, 0x37, 0x36,
          0x38, 0x2d, 0x50, 0x32, 0x35, 0x36,
        ),
      }),
      'MLKEM768-X25519': withHybridLengths({
        name: 'MLKEM768-X25519',
        kemPqKeyType: kKemPq768KeyType,
        kemPqEncapsulationKeyLength: kKemPq768EncapsulationKeyLength,
        kemPqCiphertextLength: kKemPq768CiphertextLength,
        groupName: kX25519Name,
        groupKeyType: StringPrototypeToLowerCase(kX25519Name),

        groupElementLength: kX25519KeyLength,
        groupScalarLength: kX25519KeyLength,
        groupSeedLength: kX25519KeyLength,
        label: TypedArrayOf(
          Uint8Array,
          0x5c, 0x2e, 0x2f, 0x2f, 0x5e, 0x5c,
        ),
      }),
      'MLKEM1024-P384': withHybridLengths({
        name: 'MLKEM1024-P384',
        kemPqKeyType: kKemPq1024KeyType,
        kemPqEncapsulationKeyLength: kKemPq1024EncapsulationKeyLength,
        kemPqCiphertextLength: kKemPq1024CiphertextLength,
        groupName: kEcdhName,
        groupKeyType: kEcKeyType,
        namedCurve: kP384Name,
        groupElementLength: kEcPointPrefixLength + 2 * kP384KeyLength,
        groupScalarLength: kP384KeyLength,
        groupSeedLength: kP384KeyLength,
        groupOrder: kP384Order,
        label: TypedArrayOf(
          Uint8Array,
          0x4d, 0x4c, 0x4b, 0x45, 0x4d, 0x31, 0x30,
          0x32, 0x34, 0x2d, 0x50, 0x33, 0x38, 0x34,
        ),
      }),
    };

    function operationFailure(cause) {
      return lazyDOMException(
        'The operation failed for an operation-specific reason',
        { name: 'OperationError', cause });
    }

    function dataFailure(cause) {
      return lazyDOMException('Invalid keyData', { name: 'DataError', cause });
    }

    function copyBytes(data) {
      return new Uint8Array(getBufferSourceBytes(data));
    }

    function concatBytes(chunks, length) {
      const output = new Uint8Array(length);
      let offset = 0;
      for (let n = 0; n < chunks.length; n++) {
        const chunk = chunks[n];
        TypedArrayPrototypeSet(output, chunk, offset);
        offset += TypedArrayPrototypeGetByteLength(chunk);
      }
      return output;
    }

    function bytesEqual(a, b) {
      return TypedArrayPrototypeGetByteLength(a) === TypedArrayPrototypeGetByteLength(b) &&
        timingSafeEqual(a, b);
    }

    function decodeJwkBase64Url(input) {
      return Buffer.from(input, 'base64url');
    }

    function base64urlEncode(input) {
      return Buffer.from(input).toString('base64url');
    }

    function toArrayBuffer(data) {
      return TypedArrayPrototypeGetBuffer(copyBytes(data));
    }

    function validateLength(data, length) {
      if (TypedArrayPrototypeGetByteLength(data) !== length) {
        throw lazyDOMException('Invalid keyData', 'DataError');
      }
    }

    function splitAt(data, offset) {
      return {
        __proto__: null,
        head: getByteView(data, 0, offset),
        tail: getByteView(data, offset),
      };
    }

    function splitEncapsulationKey(rawEncapsulationKey, config) {
      validateLength(rawEncapsulationKey, config.encapsulationKeyLength);
      const { head, tail } = splitAt(
        rawEncapsulationKey,
        config.kemPqEncapsulationKeyLength);
      return { __proto__: null, kemPq: head, group: tail };
    }

    function splitCiphertext(ciphertext, config) {
      const ciphertextBuffer = copyBytes(ciphertext);
      if (TypedArrayPrototypeGetByteLength(ciphertextBuffer) !==
          config.ciphertextLength) {
        throw operationFailure();
      }
      const { head, tail } = splitAt(
        ciphertextBuffer,
        config.kemPqCiphertextLength);
      return { __proto__: null, kemPq: head, group: copyBytes(tail) };
    }

    function os2ip(data) {
      let value = 0n;
      for (let n = 0; n < TypedArrayPrototypeGetLength(data); n++)
        value = (value << 8n) | BigInt(data[n]);
      return value;
    }

    function randomScalar(seed, config) {
      if (config.groupOrder === undefined)
        return copyBytes(seed);

      const { groupOrder, groupScalarLength } = config;
      for (let offset = 0;
        offset + groupScalarLength <= TypedArrayPrototypeGetLength(seed);
        offset += groupScalarLength) {
        const scalar = copyBytes(
          getByteView(seed, offset, offset + groupScalarLength));
        const value = os2ip(scalar);
        if (value !== 0n && value < groupOrder)
          return scalar;
      }

      throw operationFailure();
    }

    function importRawKeyHandle(
      keyType,
      keyData,
      format,
      asymmetricKeyType,
      namedCurve) {
      const handle = new KeyObjectHandle();
      handle.init(
        keyType,
        keyData,
        format,
        asymmetricKeyType,
        null,
        namedCurve ?? null);
      if (asymmetricKeyType === kEcKeyType && !handle.checkEcKeyData())
        throw lazyDOMException('Invalid keyData', 'DataError');
      return handle;
    }

    function importKemPqDecapsulationHandle(seed, config) {
      return importRawKeyHandle(
        kKeyTypePrivate,
        seed,
        kKeyFormatRawSeed,
        config.kemPqKeyType);
    }

    function importKemPqEncapsulationHandle(rawEncapsulationKey, config) {
      return importRawKeyHandle(
        kKeyTypePublic,
        rawEncapsulationKey,
        kKeyFormatRawPublic,
        config.kemPqKeyType);
    }

    function importGroupPrivateHandle(seed, config) {
      return importRawKeyHandle(
        kKeyTypePrivate,
        seed,
        kKeyFormatRawPrivate,
        config.groupKeyType,
        config.namedCurve);
    }

    function importGroupElementHandle(groupElement, config) {
      if (config.groupKeyType === kEcKeyType &&
          groupElement[0] !== kEcUncompressedPointPrefix) {
        throw lazyDOMException('Invalid keyData', 'DataError');
      }
      return importRawKeyHandle(
        kKeyTypePublic,
        groupElement,
        kKeyFormatRawPublic,
        config.groupKeyType,
        config.namedCurve);
    }

    function rawKemPqEncapsulationKey(handle) {
      return copyBytes(handle.rawPublicKey());
    }

    function rawGroupElement(handle, config) {
      if (config.groupKeyType === kEcKeyType) {
        return copyBytes(
          handle.exportECPublicRaw(POINT_CONVERSION_UNCOMPRESSED));
      }
      return copyBytes(handle.rawPublicKey());
    }

    function rawEncapsulationKeyFromHandles(kemPqHandle, groupHandle, config) {
      return concatBytes([
        rawKemPqEncapsulationKey(kemPqHandle),
        rawGroupElement(groupHandle, config),
      ], config.encapsulationKeyLength);
    }

    function importPublicKeyHandles(kemPq, group, config) {
      try {
        return {
          __proto__: null,
          kemPqHandle: importKemPqEncapsulationHandle(kemPq, config),
          groupHandle: importGroupElementHandle(group, config),
        };
      } catch (err) {
        throw dataFailure(err);
      }
    }

    function importPrivateKeyHandles(seedPq, groupSeed, config) {
      try {
        return {
          __proto__: null,
          kemPqHandle: importKemPqDecapsulationHandle(seedPq, config),
          groupHandle: importGroupPrivateHandle(groupSeed, config),
        };
      } catch (err) {
        throw operationFailure(err);
      }
    }

    function createPublicKeyFromComponents(
      kemPqHandle,
      groupHandle,
      config,
      extractable,
      keyUsages) {
      const usagesSet = new SafeSet(keyUsages);
      return new InternalCryptoKey(
        kemPqHandle,
        { name: config.name },
        getUsagesMask(usagesSet),
        extractable,
        groupHandle);
    }

    function createPrivateKeyFromComponents(
      kemPqHandle,
      groupHandle,
      seed,
      config,
      extractable,
      keyUsages) {
      const usagesSet = new SafeSet(keyUsages);
      return new InternalCryptoKey(
        kemPqHandle,
        { name: config.name },
        getUsagesMask(usagesSet),
        extractable,
        groupHandle,
        seed);
    }

    function createPublicKeyFromRaw(
      rawEncapsulationKey,
      config,
      extractable,
      keyUsages) {
      const { kemPq, group } = splitEncapsulationKey(rawEncapsulationKey, config);
      const { kemPqHandle, groupHandle } =
        importPublicKeyHandles(kemPq, group, config);

      return createPublicKeyFromComponents(
        kemPqHandle,
        groupHandle,
        config,
        extractable,
        keyUsages);
    }

    function expandSeed(seed, config) {
      validateLength(seed, kSeedLength);

      const expanded = copyBytes(hash('shake256', seed, {
        outputEncoding: 'buffer',
        outputLength: kKemPqSeedLength + config.groupSeedLength,
      }));

      const { head, tail } = splitAt(expanded, kKemPqSeedLength);
      return {
        __proto__: null,
        seedPq: copyBytes(head),
        groupSeed: randomScalar(tail, config),
      };
    }

    function deriveKeyPair(
      seed,
      config,
      extractable,
      decapsulationKeyUsages,
      encapsulationKeyUsages) {
      const { seedPq, groupSeed } = expandSeed(seed, config);
      const { kemPqHandle, groupHandle } =
        importPrivateKeyHandles(seedPq, groupSeed, config);

      const privateKey = createPrivateKeyFromComponents(
        kemPqHandle,
        groupHandle,
        seed,
        config,
        extractable,
        decapsulationKeyUsages);

      if (encapsulationKeyUsages === undefined)
        return { __proto__: null, privateKey };

      const publicKey = createPublicKeyFromRaw(
        rawEncapsulationKeyFromHandles(
          kemPqHandle,
          groupHandle,
          config),
        config,
        true,
        encapsulationKeyUsages);
      return { __proto__: null, privateKey, publicKey };
    }

    function getHybridKeyHandles(key) {
      const kemPqHandle = getCryptoKeyHandle(key);
      const groupHandle = getCryptoKeySecondaryHandle(key);
      if (groupHandle === undefined) {
        throw operationFailure();
      }
      return { __proto__: null, kemPqHandle, groupHandle };
    }

    function getHybridSeed(key) {
      const seed = getCryptoKeySeedData(key);
      if (seed === undefined) {
        throw operationFailure();
      }
      return copyBytes(seed);
    }

    function getHybridKeyContext(key) {
      const config = kAlgorithms[getCryptoKeyAlgorithm(key).name];
      const { kemPqHandle, groupHandle } = getHybridKeyHandles(key);
      return { __proto__: null, config, kemPqHandle, groupHandle };
    }

    function requireHybridKeyContext(key, type, message) {
      if (getCryptoKeyType(key) !== type)
        throw lazyDOMException(message, 'InvalidAccessError');
      return getHybridKeyContext(key);
    }

    function deriveGroupBits(publicHandle, privateHandle) {
      const bits = jobPromise(() => new DHBitsJob(
        kCryptoJobWebCrypto,
        publicHandle,
        undefined,
        undefined,
        undefined,
        undefined,
        privateHandle,
        undefined,
        undefined,
        undefined,
        undefined));
      return jobPromiseThen(
        bits,
        (bits) => copyBytes(bits),
        (err) => { throw operationFailure(err); });
    }

    function combineSharedSecret(
      sharedSecretPq,
      sharedSecretT,
      ciphertextT,
      encapsulationKey,
      config) {

      const encapsulationKeyT = getByteView(
        encapsulationKey,
        config.kemPqEncapsulationKeyLength);
      const inputLength =
        TypedArrayPrototypeGetByteLength(sharedSecretPq) +
        TypedArrayPrototypeGetByteLength(sharedSecretT) +
        TypedArrayPrototypeGetByteLength(ciphertextT) +
        TypedArrayPrototypeGetByteLength(encapsulationKeyT) +
        TypedArrayPrototypeGetByteLength(config.label);

      const input = concatBytes([
        sharedSecretPq,
        sharedSecretT,
        ciphertextT,
        encapsulationKeyT,
        config.label,
      ], inputLength);

      return copyBytes(hash('sha3-256', input, {
        outputEncoding: 'buffer',
      }));
    }

    function getGenerateKeyUsages(name, keyUsages) {
      const usageSet = validateKeyUsages(keyUsages, kUsages.keygen, name);
      const usages = getKeyPairUsages(usageSet, kUsages);
      validateUsagesNotEmpty(usages.private);

      return {
        __proto__: null,
        privateUsages: usages.private,
        publicUsages: usages.public,
      };
    }

    function importJwkKey(input, name, config, extractable, usagesSet) {
      const isPublic = input.priv === undefined;
      verifyAcceptableKeyUse(
        name,
        usagesSet,
        isPublic ? kUsages.public : kUsages.private);
      validateJwk(input, 'AKP', extractable, usagesSet, 'enc');
      if (input.alg !== name) {
        throw lazyDOMException(
          'JWK "alg" Parameter and algorithm name mismatch',
          'DataError');
      }

      const rawEncapsulationKey = decodeJwkBase64Url(input.pub);
      validateLength(rawEncapsulationKey, config.encapsulationKeyLength);
      if (isPublic) {
        return createPublicKeyFromRaw(
          rawEncapsulationKey,
          config,
          extractable,
          usagesSet);
      }

      const { privateKey } = deriveKeyPair(
        decodeJwkBase64Url(input.priv),
        config,
        extractable,
        usagesSet);
      const { kemPqHandle, groupHandle } = getHybridKeyHandles(privateKey);
      const derivedRawEncapsulationKey =
        rawEncapsulationKeyFromHandles(kemPqHandle, groupHandle, config);
      if (!bytesEqual(derivedRawEncapsulationKey, rawEncapsulationKey))
        throw lazyDOMException('Invalid keyData', 'DataError');
      return privateKey;
    }

    function exportJwkKey(key, rawEncapsulationKey, config) {
      const jwk = {
        kty: 'AKP',
        alg: config.name,
        pub: base64urlEncode(rawEncapsulationKey),
        key_ops: getUsagesFromMask(getCryptoKeyUsagesMask(key)),
        ext: getCryptoKeyExtractable(key),
      };
      if (getCryptoKeyType(key) === 'private')
        setOwnProperty(jwk, 'priv', base64urlEncode(getHybridSeed(key)));
      return jwk;
    }

    function kemHybridGenerateKey(algorithm, extractable, keyUsages) {
      const { name } = algorithm;
      const config = kAlgorithms[name];
      const { privateUsages, publicUsages } =
        getGenerateKeyUsages(name, keyUsages);

      const keyPair = deriveKeyPair(
        copyBytes(randomBytes(kSeedLength)),
        config,
        extractable,
        privateUsages,
        publicUsages);
      return { publicKey: keyPair.publicKey, privateKey: keyPair.privateKey };
    }

    function kemHybridImportKey(
      format,
      input,
      algorithm,
      extractable,
      keyUsages) {

      const { name } = algorithm;
      const config = kAlgorithms[name];
      const usagesSet = new SafeSet(keyUsages);

      switch (format) {
        case 'raw-public': {
          verifyAcceptableKeyUse(name, usagesSet, kUsages.public);
          return createPublicKeyFromRaw(
            copyBytes(input),
            config,
            extractable,
            usagesSet);
        }
        case 'raw-seed': {
          verifyAcceptableKeyUse(name, usagesSet, kUsages.private);
          return deriveKeyPair(
            copyBytes(input),
            config,
            extractable,
            usagesSet).privateKey;
        }
        case 'jwk':
          return importJwkKey(input, name, config, extractable, usagesSet);
        default:
          return undefined;
      }
    }

    function kemHybridExportKey(key, format) {
      const { config, kemPqHandle, groupHandle } = getHybridKeyContext(key);
      const rawEncapsulationKey =
        rawEncapsulationKeyFromHandles(kemPqHandle, groupHandle, config);
      switch (format) {
        case 'raw-public':
          return toArrayBuffer(rawEncapsulationKey);
        case 'raw-seed':
          if (getCryptoKeyType(key) === 'private') {
            return toArrayBuffer(getHybridSeed(key));
          }
          return undefined;
        case 'jwk':
          return exportJwkKey(key, rawEncapsulationKey, config);
        default:
          return undefined;
      }
    }

    function kemHybridGetPublicKey(privateKey, keyUsages) {
      const { config, kemPqHandle, groupHandle } =
        getHybridKeyContext(privateKey);
      const usageSet = new SafeSet(keyUsages);
      verifyAcceptableKeyUse(config.name, usageSet, kUsages.public);
      return createPublicKeyFromRaw(
        rawEncapsulationKeyFromHandles(kemPqHandle, groupHandle, config),
        config,
        true,
        usageSet);
    }

    function generateEphemeralGroupScalar(config) {
      const seed = randomScalar(
        copyBytes(randomBytes(config.groupSeedLength)),
        config);
      return importGroupPrivateHandle(seed, config);
    }

    function continueJob(promise, reject, onFulfilled) {
      jobPromiseThen(promise, (value) => {
        try {
          onFulfilled(value);
        } catch (err) {
          reject(err);
        }
      }, reject);
    }

    function resolveJob(promise, resolve, reject, onFulfilled) {
      continueJob(promise, reject, (value) => {
        resolveWebCryptoResult(resolve, onFulfilled(value));
      });
    }

    function prepareEncapsulationGroup(kemPqHandle, groupHandle, config) {
      const ephemeralGroupHandle = generateEphemeralGroupScalar(config);
      const ciphertextT = rawGroupElement(ephemeralGroupHandle, config);
      const sharedSecretT = deriveGroupBits(
        groupHandle,
        ephemeralGroupHandle);
      return {
        __proto__: null,
        ciphertextT,
        sharedSecretT,
        rawEncapsulationKey:
          rawEncapsulationKeyFromHandles(kemPqHandle, groupHandle, config),
      };
    }

    function hybridEncapsulationResult(encapsPq, sharedSecretT, group, config) {
      const sharedKey = combineSharedSecret(
        copyBytes(encapsPq.sharedKey),
        sharedSecretT,
        group.ciphertextT,
        group.rawEncapsulationKey,
        config);
      const ciphertext = concatBytes([
        copyBytes(encapsPq.ciphertext),
        group.ciphertextT,
      ], config.ciphertextLength);

      return {
        sharedKey: toArrayBuffer(sharedKey),
        ciphertext: toArrayBuffer(ciphertext),
      };
    }

    function importCiphertextGroupHandle(ciphertextT, config) {
      try {
        return importGroupElementHandle(ciphertextT, config);
      } catch (err) {
        throw operationFailure(err);
      }
    }

    function kemHybridEncaps(encapsulationKey) {
      const { config, kemPqHandle, groupHandle } = requireHybridKeyContext(
        encapsulationKey,
        'public',
        'Key must be a public key');
      const encapsPq = jobPromise(() => new KEMEncapsulateJob(
        kCryptoJobWebCrypto,
        kemPqHandle,
        undefined,
        undefined,
        undefined,
        undefined));
      const {
        promise,
        resolve,
        reject,
      } = PromiseWithResolvers();

      continueJob(encapsPq, reject, (encapsPq) => {
        const group = prepareEncapsulationGroup(
          kemPqHandle,
          groupHandle,
          config);
        resolveJob(group.sharedSecretT, resolve, reject, (sharedSecretT) =>
          hybridEncapsulationResult(encapsPq, sharedSecretT, group, config));
      });

      return promise;
    }

    function kemHybridDecaps(decapsulationKey, ciphertext) {
      const { config, kemPqHandle, groupHandle } = requireHybridKeyContext(
        decapsulationKey,
        'private',
        'Key must be a private key');
      const { kemPq: ciphertextPq, group: ciphertextT } =
        splitCiphertext(ciphertext, config);
      const groupPublicHandle =
        importCiphertextGroupHandle(ciphertextT, config);

      const sharedSecretPq = jobPromise(() => new KEMDecapsulateJob(
        kCryptoJobWebCrypto,
        kemPqHandle,
        undefined,
        undefined,
        undefined,
        undefined,
        ciphertextPq));
      const {
        promise,
        resolve,
        reject,
      } = PromiseWithResolvers();

      continueJob(sharedSecretPq, reject, (sharedSecretPq) => {
        const sharedSecretT = deriveGroupBits(
          groupPublicHandle,
          groupHandle);
        resolveJob(sharedSecretT, resolve, reject, (sharedSecretT) =>
          toArrayBuffer(combineSharedSecret(
            copyBytes(sharedSecretPq),
            sharedSecretT,
            ciphertextT,
            rawEncapsulationKeyFromHandles(kemPqHandle, groupHandle, config),
            config)));
      });

      return promise;
    }

    module.exports = {
      kemHybridDecaps,
      kemHybridEncaps,
      kemHybridExportKey,
      kemHybridGenerateKey,
      kemHybridGetPublicKey,
      kemHybridImportKey,
    };
  },

  "internal/crypto/mac": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      StringPrototypeSubstring,
    } = primordials;

    const {
      HmacJob,
      KmacJob,
      kCryptoJobWebCrypto,
      kSignJobModeSign,
      kSignJobModeVerify,
      SecretKeyGenJob,
    } = internalBinding('crypto');

    const {
      getBlockSize,
      getUsagesMask,
      jobPromise,
      normalizeHashName,
      numBitsToBytes,
      truncateToBitLength,
      validateKmacKeyLength,
      validateAlgorithm,
    } = require('internal/crypto/util');

    const {
      lazyDOMException,
    } = require('internal/util');

    const {
      InternalCryptoKey,
      getCryptoKeyAlgorithm,
      getCryptoKeyHandle,
    } = require('internal/crypto/keys');

    const {
      importJwkSecretKey,
      importSecretKey,
      validateJwk,
      validateKeyUsages,
      validateUsagesNotEmpty,
    } = require('internal/crypto/webcrypto_util');

    const kUsages = ['sign', 'verify'];

    function normalizeKeyLength(handle, algorithm) {
      let length = handle.getSymmetricKeySize() * 8;
      if (length === 0 && algorithm.name === 'HMAC')
        throw lazyDOMException('Zero-length key is not supported', 'DataError');

      if (algorithm.length !== undefined) {
        const byteLength = numBitsToBytes(algorithm.length);
        if (byteLength !== handle.getSymmetricKeySize())
          throw lazyDOMException('Invalid key length', 'DataError');

        if (algorithm.length % 8 !== 0) {
          handle = importSecretKey(
            truncateToBitLength(algorithm.length, handle.export()));
        }

        length = algorithm.length;
      }

      if (algorithm.name === 'KMAC128' || algorithm.name === 'KMAC256')
        validateKmacKeyLength(length);

      return { handle, length };
    }

    function hmacGenerateKey(algorithm, extractable, usages) {
      const {
        hash,
        name,
      } = algorithm;

      const usageSet = validateKeyUsages(usages, kUsages, name);
      validateAlgorithm(algorithm, 'generateKey');
      const { length = getBlockSize(hash.name) } = algorithm;
      validateUsagesNotEmpty(usageSet);

      return jobPromise(() => new SecretKeyGenJob(
        kCryptoJobWebCrypto,
        length,
        { name, length, hash },
        getUsagesMask(usageSet),
        extractable));
    }

    function kmacGenerateKey(algorithm, extractable, usages) {
      const {
        name,
        length = {
          __proto__: null,
          KMAC128: 128,
          KMAC256: 256,
        }[name],
      } = algorithm;

      const usageSet = validateKeyUsages(usages, kUsages, name);
      validateAlgorithm(algorithm, 'generateKey');
      validateUsagesNotEmpty(usageSet);

      return jobPromise(() => new SecretKeyGenJob(
        kCryptoJobWebCrypto,
        length,
        { name, length },
        getUsagesMask(usageSet),
        extractable));
    }

    function macImportKey(
      format,
      keyData,
      algorithm,
      extractable,
      usages,
    ) {
      const isHmac = algorithm.name === 'HMAC';
      validateAlgorithm(algorithm, 'importKey');
      const usagesSet = validateKeyUsages(
        usages, kUsages, algorithm.name);
      let handle;
      let length;
      switch (format) {
        case 'KeyObjectHandle': {
          handle = keyData;
          break;
        }
        case 'raw-secret':
        case 'raw': {
          if (format === 'raw' && !isHmac) {
            return undefined;
          }
          handle = importSecretKey(keyData);
          break;
        }
        case 'jwk': {
          validateJwk(keyData, 'oct', extractable, usagesSet, 'sig');

          if (keyData.alg !== undefined) {
            const expected = isHmac ?
              normalizeHashName(algorithm.hash.name, normalizeHashName.kContextJwkHmac) :
              `K${StringPrototypeSubstring(algorithm.name, 4)}`;
            if (expected && keyData.alg !== expected)
              throw lazyDOMException(
                'JWK "alg" does not match the requested algorithm',
                'DataError');
          }

          handle = importJwkSecretKey(keyData);
          break;
        }
        default:
          return undefined;
      }

      ({ handle, length } = normalizeKeyLength(handle, algorithm));

      const algorithmObject = {
        name: algorithm.name,
        length,
      };

      if (isHmac) {
        algorithmObject.hash = algorithm.hash;
      }

      return new InternalCryptoKey(
        handle,
        algorithmObject,
        getUsagesMask(usagesSet),
        extractable);
    }

    function hmacSignVerify(key, data, algorithm, signature) {
      const mode = signature === undefined ? kSignJobModeSign : kSignJobModeVerify;
      return jobPromise(() => new HmacJob(
        kCryptoJobWebCrypto,
        mode,
        normalizeHashName(getCryptoKeyAlgorithm(key).hash.name),
        getCryptoKeyHandle(key),
        data,
        signature));
    }

    function kmacSignVerify(key, data, algorithm, signature) {
      validateAlgorithm(algorithm, 'sign');
      const mode = signature === undefined ? kSignJobModeSign : kSignJobModeVerify;
      return jobPromise(() => new KmacJob(
        kCryptoJobWebCrypto,
        mode,
        getCryptoKeyHandle(key),
        algorithm.name,
        algorithm.customization,
        algorithm.outputLength,
        data,
        signature));
    }

    module.exports = {
      macImportKey,
      hmacGenerateKey,
      hmacSignVerify,
      kmacGenerateKey,
      kmacSignVerify,
    };
  },

  "internal/crypto/ml_dsa": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      StringPrototypeToLowerCase,
      TypedArrayPrototypeGetBuffer,
      TypedArrayPrototypeGetByteLength,
    } = primordials;

    const {
      SignJob,
      kCryptoJobWebCrypto,
      kKeyFormatDER,
      kKeyFormatRawPublic,
      kKeyFormatRawSeed,
      kKeyTypePublic,
      kSignJobModeSign,
      kSignJobModeVerify,
      kWebCryptoKeyFormatRaw,
      kWebCryptoKeyFormatPKCS8,
      kWebCryptoKeyFormatSPKI,
      NamedKeyPairGenJob,
    } = internalBinding('crypto');

    const {
      getUsagesMask,
      jobPromise,
      toUsagesSet,
      validateAlgorithm,
      getBufferSourceByteLength,
    } = require('internal/crypto/util');

    const {
      lazyDOMException,
    } = require('internal/util');

    const {
      getCryptoKeyHandle,
      getCryptoKeyType,
      InternalCryptoKey,
    } = require('internal/crypto/keys');

    const {
      createKeyUsages,
      getKeyPairUsages,
      importDerKey,
      importJwkKey,
      importRawKey,
      validateJwk,
      validateKeyUsages,
      validateUsagesNotEmpty,
      verifyAcceptableKeyUse,
    } = require('internal/crypto/webcrypto_util');

    const kUsages = createKeyUsages(['verify'], ['sign']);

    function mlDsaGenerateKey(algorithm, extractable, usages) {
      const { name } = algorithm;
      const usagesSet = validateKeyUsages(usages, kUsages.keygen, name);

      const keyAlgorithm = { name };
      const keyUsages = getKeyPairUsages(usagesSet, kUsages);
      validateUsagesNotEmpty(keyUsages.private);

      return jobPromise(() => new NamedKeyPairGenJob(
        kCryptoJobWebCrypto,
        name,
        keyAlgorithm,
        getUsagesMask(keyUsages.public),
        getUsagesMask(keyUsages.private),
        extractable));
    }

    function mlDsaExportKey(key, format) {
      try {
        const handle = getCryptoKeyHandle(key);
        switch (format) {
          case kWebCryptoKeyFormatRaw: {
            return TypedArrayPrototypeGetBuffer(
              getCryptoKeyType(key) === 'private' ? handle.rawSeed() : handle.rawPublicKey());
          }
          case kWebCryptoKeyFormatSPKI: {
            return TypedArrayPrototypeGetBuffer(
              handle.export(kKeyFormatDER, kWebCryptoKeyFormatSPKI));
          }
          case kWebCryptoKeyFormatPKCS8: {
            const pkcs8 = handle.export(
              kKeyFormatDER, kWebCryptoKeyFormatPKCS8, null, null);

            if (TypedArrayPrototypeGetByteLength(pkcs8) !== 54) {
              throw lazyDOMException(
                'The operation failed for an operation-specific reason',
                { name: 'OperationError' });
            }
            return TypedArrayPrototypeGetBuffer(pkcs8);
          }
          default:
            return undefined;
        }
      } catch (err) {
        throw lazyDOMException(
          'The operation failed for an operation-specific reason',
          { name: 'OperationError', cause: err });
      }
    }

    function mlDsaImportKey(
      format,
      keyData,
      algorithm,
      extractable,
      usages) {

      const { name } = algorithm;
      let handle;
      const usagesSet = toUsagesSet(usages);
      switch (format) {
        case 'KeyObjectHandle':
          verifyAcceptableKeyUse(
            name,
            usagesSet,
            keyData.getKeyType() === kKeyTypePublic ?
              kUsages.public :
              kUsages.private);
          handle = keyData;
          break;
        case 'spki': {
          verifyAcceptableKeyUse(name, usagesSet, kUsages.public);
          handle = importDerKey(keyData, true);
          break;
        }
        case 'pkcs8': {
          verifyAcceptableKeyUse(name, usagesSet, kUsages.private);

          const privOnlyLengths = {
            '__proto__': null,
            'ML-DSA-44': 2588,
            'ML-DSA-65': 4060,
            'ML-DSA-87': 4924,
          };
          if (getBufferSourceByteLength(keyData) === privOnlyLengths[name]) {
            throw lazyDOMException(
              'Importing an ML-DSA PKCS#8 key without a seed is not supported',
              'NotSupportedError');
          }

          handle = importDerKey(keyData, false);
          break;
        }
        case 'jwk': {
          const isPublic = keyData.priv === undefined;
          verifyAcceptableKeyUse(
            name,
            usagesSet,
            isPublic ? kUsages.public : kUsages.private);

          validateJwk(keyData, 'AKP', extractable, usagesSet, 'sig');

          if (keyData.alg !== name)
            throw lazyDOMException(
              'JWK "alg" Parameter and algorithm name mismatch', 'DataError');

          handle = importJwkKey(isPublic, keyData);
          break;
        }
        case 'raw-public':
        case 'raw-seed': {
          const isPublic = format === 'raw-public';
          verifyAcceptableKeyUse(
            name,
            usagesSet,
            isPublic ? kUsages.public : kUsages.private);
          handle = importRawKey(isPublic, keyData,
                                isPublic ? kKeyFormatRawPublic : kKeyFormatRawSeed,
                                StringPrototypeToLowerCase(name));
          break;
        }
        default:
          return undefined;
      }

      if (handle.getAsymmetricKeyType() !== StringPrototypeToLowerCase(name)) {
        throw lazyDOMException('Invalid key type', 'DataError');
      }

      return new InternalCryptoKey(
        handle,
        { name },
        getUsagesMask(usagesSet),
        extractable);
    }

    function mlDsaSignVerify(key, data, algorithm, signature) {
      const mode = signature === undefined ? kSignJobModeSign : kSignJobModeVerify;
      const type = mode === kSignJobModeSign ? 'private' : 'public';

      if (getCryptoKeyType(key) !== type)
        throw lazyDOMException(`Key must be a ${type} key`, 'InvalidAccessError');

      validateAlgorithm(algorithm, mode === kSignJobModeSign ? 'sign' : 'verify');

      return jobPromise(() => new SignJob(
        kCryptoJobWebCrypto,
        mode,
        getCryptoKeyHandle(key),
        undefined,
        undefined,
        undefined,
        undefined,
        data,
        undefined,
        undefined,
        undefined,
        undefined,
        algorithm.context,
        signature));
    }

    module.exports = {
      mlDsaExportKey,
      mlDsaImportKey,
      mlDsaGenerateKey,
      mlDsaSignVerify,
    };
  },

  "internal/crypto/ml_kem": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      StringPrototypeToLowerCase,
      TypedArrayPrototypeGetBuffer,
      TypedArrayPrototypeGetByteLength,
    } = primordials;

    const {
      kCryptoJobWebCrypto,
      KEMDecapsulateJob,
      KEMEncapsulateJob,
      kKeyFormatDER,
      kKeyFormatRawPublic,
      kKeyFormatRawSeed,
      kKeyTypePublic,
      kWebCryptoKeyFormatPKCS8,
      kWebCryptoKeyFormatRaw,
      kWebCryptoKeyFormatSPKI,
      NamedKeyPairGenJob,
    } = internalBinding('crypto');

    const {
      getUsagesMask,
      jobPromise,
      toUsagesSet,
      getBufferSourceByteLength,
    } = require('internal/crypto/util');

    const {
      lazyDOMException,
    } = require('internal/util');

    const {
      getCryptoKeyHandle,
      getCryptoKeyType,
      InternalCryptoKey,
    } = require('internal/crypto/keys');

    const {
      createKeyUsages,
      getKeyPairUsages,
      importDerKey,
      importJwkKey,
      importRawKey,
      validateJwk,
      validateKeyUsages,
      validateUsagesNotEmpty,
      verifyAcceptableKeyUse,
    } = require('internal/crypto/webcrypto_util');

    const kUsages = createKeyUsages(
      ['encapsulateKey', 'encapsulateBits'],
      ['decapsulateKey', 'decapsulateBits']);

    function mlKemGenerateKey(algorithm, extractable, usages) {
      const { name } = algorithm;
      const usagesSet = validateKeyUsages(usages, kUsages.keygen, name);

      const keyAlgorithm = { name };
      const keyUsages = getKeyPairUsages(usagesSet, kUsages);
      validateUsagesNotEmpty(keyUsages.private);

      return jobPromise(() => new NamedKeyPairGenJob(
        kCryptoJobWebCrypto,
        name,
        keyAlgorithm,
        getUsagesMask(keyUsages.public),
        getUsagesMask(keyUsages.private),
        extractable));
    }

    function mlKemExportKey(key, format) {
      try {
        const handle = getCryptoKeyHandle(key);
        switch (format) {
          case kWebCryptoKeyFormatRaw: {
            return TypedArrayPrototypeGetBuffer(
              getCryptoKeyType(key) === 'private' ? handle.rawSeed() : handle.rawPublicKey());
          }
          case kWebCryptoKeyFormatSPKI: {
            return TypedArrayPrototypeGetBuffer(
              handle.export(kKeyFormatDER, kWebCryptoKeyFormatSPKI));
          }
          case kWebCryptoKeyFormatPKCS8: {
            const pkcs8 = handle.export(
              kKeyFormatDER, kWebCryptoKeyFormatPKCS8, null, null);

            if (TypedArrayPrototypeGetByteLength(pkcs8) !== 86) {
              throw lazyDOMException(
                'The operation failed for an operation-specific reason',
                { name: 'OperationError' });
            }
            return TypedArrayPrototypeGetBuffer(pkcs8);
          }
          default:
            return undefined;
        }
      } catch (err) {
        throw lazyDOMException(
          'The operation failed for an operation-specific reason',
          { name: 'OperationError', cause: err });
      }
    }

    function mlKemImportKey(
      format,
      keyData,
      algorithm,
      extractable,
      usages) {

      const { name } = algorithm;
      let handle;
      const usagesSet = toUsagesSet(usages);
      switch (format) {
        case 'KeyObjectHandle':
          verifyAcceptableKeyUse(
            name,
            usagesSet,
            keyData.getKeyType() === kKeyTypePublic ?
              kUsages.public :
              kUsages.private);
          handle = keyData;
          break;
        case 'spki': {
          verifyAcceptableKeyUse(name, usagesSet, kUsages.public);
          handle = importDerKey(keyData, true);
          break;
        }
        case 'pkcs8': {
          verifyAcceptableKeyUse(name, usagesSet, kUsages.private);

          const privOnlyLengths = {
            '__proto__': null,
            'ML-KEM-512': 1660,
            'ML-KEM-768': 2428,
            'ML-KEM-1024': 3196,
          };
          if (getBufferSourceByteLength(keyData) === privOnlyLengths[name]) {
            throw lazyDOMException(
              'Importing an ML-KEM PKCS#8 key without a seed is not supported',
              'NotSupportedError');
          }

          handle = importDerKey(keyData, false);
          break;
        }
        case 'raw-public':
        case 'raw-seed': {
          const isPublic = format === 'raw-public';
          verifyAcceptableKeyUse(
            name,
            usagesSet,
            isPublic ? kUsages.public : kUsages.private);
          handle = importRawKey(isPublic, keyData,
                                isPublic ? kKeyFormatRawPublic : kKeyFormatRawSeed,
                                StringPrototypeToLowerCase(name));
          break;
        }
        case 'jwk': {
          const isPublic = keyData.priv === undefined;
          verifyAcceptableKeyUse(
            name,
            usagesSet,
            isPublic ? kUsages.public : kUsages.private);

          validateJwk(keyData, 'AKP', extractable, usagesSet, 'enc');

          if (keyData.alg !== name)
            throw lazyDOMException(
              'JWK "alg" Parameter and algorithm name mismatch', 'DataError');

          handle = importJwkKey(isPublic, keyData);
          break;
        }
        default:
          return undefined;
      }

      if (handle.getAsymmetricKeyType() !== StringPrototypeToLowerCase(name)) {
        throw lazyDOMException('Invalid key type', 'DataError');
      }

      return new InternalCryptoKey(
        handle,
        { name },
        getUsagesMask(usagesSet),
        extractable);
    }

    function mlKemEncapsulate(encapsulationKey) {
      if (getCryptoKeyType(encapsulationKey) !== 'public') {
        throw lazyDOMException(`Key must be a public key`, 'InvalidAccessError');
      }

      return jobPromise(() => new KEMEncapsulateJob(
        kCryptoJobWebCrypto,
        getCryptoKeyHandle(encapsulationKey),
        undefined,
        undefined,
        undefined,
        undefined));
    }

    function mlKemDecapsulate(decapsulationKey, ciphertext) {
      if (getCryptoKeyType(decapsulationKey) !== 'private') {
        throw lazyDOMException(`Key must be a private key`, 'InvalidAccessError');
      }

      return jobPromise(() => new KEMDecapsulateJob(
        kCryptoJobWebCrypto,
        getCryptoKeyHandle(decapsulationKey),
        undefined,
        undefined,
        undefined,
        undefined,
        ciphertext));
    }

    module.exports = {
      mlKemExportKey,
      mlKemImportKey,
      mlKemEncapsulate,
      mlKemDecapsulate,
      mlKemGenerateKey,
    };
  },

  "internal/crypto/rsa": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      TypedArrayPrototypeGetBuffer,
      TypedArrayPrototypeGetByteOffset,
      TypedArrayPrototypeGetLength,
      Uint8Array,
    } = primordials;

    const {
      RSACipherJob,
      SignJob,
      kCryptoJobWebCrypto,
      kKeyFormatDER,
      kKeyTypePublic,
      kSignJobModeSign,
      kSignJobModeVerify,
      kKeyVariantRSA_OAEP,
      kKeyVariantRSA_SSA_PKCS1_v1_5,
      kWebCryptoCipherEncrypt,
      kWebCryptoKeyFormatPKCS8,
      kWebCryptoKeyFormatSPKI,
      RsaKeyPairGenJob,
      RSA_PKCS1_PSS_PADDING,
    } = internalBinding('crypto');

    const {
      isInt32,
    } = require('internal/validators');

    const {
      bigIntArrayToUnsignedInt,
      getUsagesMask,
      jobPromise,
      jobPromiseThen,
      normalizeHashName,
      validateAlgorithm,
      validateMaxBufferLength,
      toUsagesSet,
    } = require('internal/crypto/util');

    const {
      lazyDOMException,
    } = require('internal/util');

    const {
      InternalCryptoKey,
      getCryptoKeyAlgorithm,
      getCryptoKeyHandle,
      getCryptoKeyType,
    } = require('internal/crypto/keys');

    const {
      createKeyUsages,
      getKeyPairUsages,
      importDerKey,
      importJwkKey,
      validateJwk,
      validateKeyUsages,
      validateUsagesNotEmpty,
      verifyAcceptableKeyUse,
    } = require('internal/crypto/webcrypto_util');

    const kOaepUsages = createKeyUsages(
      ['encrypt', 'wrapKey'],
      ['decrypt', 'unwrapKey']);

    const kSignVerifyUsages = createKeyUsages(['verify'], ['sign']);

    const kUsages = {
      '__proto__': null,
      'RSA-OAEP': kOaepUsages,
      'RSA-PSS': kSignVerifyUsages,
      'RSASSA-PKCS1-v1_5': kSignVerifyUsages,
    };

    function validateRsaOaepAlgorithm(algorithm) {
      if (algorithm.label !== undefined) {
        validateMaxBufferLength(algorithm.label, 'algorithm.label');
      }
    }

    function rsaOaepCipher(mode, key, data, algorithm) {
      validateRsaOaepAlgorithm(algorithm);

      const type = mode === kWebCryptoCipherEncrypt ? 'public' : 'private';
      if (getCryptoKeyType(key) !== type) {
        throw lazyDOMException(
          'The requested operation is not valid for the provided key',
          'InvalidAccessError');
      }

      return jobPromise(() => new RSACipherJob(
        kCryptoJobWebCrypto,
        mode,
        getCryptoKeyHandle(key),
        data,
        kKeyVariantRSA_OAEP,
        normalizeHashName(getCryptoKeyAlgorithm(key).hash.name),
        algorithm.label));
    }

    function rsaKeyGenerate(
      algorithm,
      extractable,
      usages,
    ) {
      const {
        name,
        modulusLength,
        publicExponent,
        hash,
      } = algorithm;

      const allowedUsages = kUsages[name];
      const usagesSet = validateKeyUsages(usages, allowedUsages.keygen, name);
      validateAlgorithm(algorithm, 'generateKey');
      const publicExponentConverted = bigIntArrayToUnsignedInt(publicExponent);
      let firstNonzeroByte = 0;
      while (publicExponent[firstNonzeroByte] === 0)
        firstNonzeroByte++;

      const keyAlgorithm = {
        name,
        modulusLength,
        publicExponent: new Uint8Array(
          TypedArrayPrototypeGetBuffer(publicExponent),
          TypedArrayPrototypeGetByteOffset(publicExponent) + firstNonzeroByte,
          TypedArrayPrototypeGetLength(publicExponent) - firstNonzeroByte),
        hash,
      };

      const keyUsages = getKeyPairUsages(usagesSet, allowedUsages);
      validateUsagesNotEmpty(keyUsages.private);

      return jobPromiseThen(jobPromise(() => new RsaKeyPairGenJob(
        kCryptoJobWebCrypto,
        kKeyVariantRSA_SSA_PKCS1_v1_5,
        modulusLength,
        publicExponentConverted,
        keyAlgorithm,
        getUsagesMask(keyUsages.public),
        getUsagesMask(keyUsages.private),
        extractable)), (result) => {
        const { modulusLength: actualModulusLength } =
          getCryptoKeyHandle(result.publicKey).keyDetail({ __proto__: null });
        getCryptoKeyAlgorithm(result.publicKey).modulusLength = actualModulusLength;
        getCryptoKeyAlgorithm(result.privateKey).modulusLength = actualModulusLength;
        return result;
      });
    }

    function rsaExportKey(key, format) {
      try {
        switch (format) {
          case kWebCryptoKeyFormatSPKI: {
            return TypedArrayPrototypeGetBuffer(
              getCryptoKeyHandle(key).export(kKeyFormatDER, kWebCryptoKeyFormatSPKI));
          }
          case kWebCryptoKeyFormatPKCS8: {
            return TypedArrayPrototypeGetBuffer(
              getCryptoKeyHandle(key).export(kKeyFormatDER, kWebCryptoKeyFormatPKCS8, null, null));
          }
          default:
            return undefined;
        }
      } catch (err) {
        throw lazyDOMException(
          'The operation failed for an operation-specific reason',
          { name: 'OperationError', cause: err });
      }
    }

    function rsaImportKey(
      format,
      keyData,
      algorithm,
      extractable,
      usages) {
      const allowedUsages = kUsages[algorithm.name];
      const usagesSet = toUsagesSet(usages);
      let handle;
      switch (format) {
        case 'KeyObjectHandle':
          verifyAcceptableKeyUse(
            algorithm.name,
            usagesSet,
            keyData.getKeyType() === kKeyTypePublic ?
              allowedUsages.public :
              allowedUsages.private);
          handle = keyData;
          break;
        case 'spki': {
          verifyAcceptableKeyUse(
            algorithm.name, usagesSet, allowedUsages.public);
          handle = importDerKey(keyData, true);
          break;
        }
        case 'pkcs8': {
          verifyAcceptableKeyUse(
            algorithm.name, usagesSet, allowedUsages.private);
          handle = importDerKey(keyData, false);
          break;
        }
        case 'jwk': {
          const isPublic = keyData.d === undefined;
          verifyAcceptableKeyUse(
            algorithm.name,
            usagesSet,
            isPublic ? allowedUsages.public : allowedUsages.private);

          const expectedUse = algorithm.name === 'RSA-OAEP' ? 'enc' : 'sig';
          validateJwk(keyData, 'RSA', extractable, usagesSet, expectedUse);

          if (keyData.alg !== undefined) {
            const expected =
              normalizeHashName(algorithm.hash.name,
                                algorithm.name === 'RSASSA-PKCS1-v1_5' ? normalizeHashName.kContextJwkRsa :
                                  algorithm.name === 'RSA-PSS' ? normalizeHashName.kContextJwkRsaPss :
                                    normalizeHashName.kContextJwkRsaOaep);

            if (keyData.alg !== expected)
              throw lazyDOMException(
                'JWK "alg" does not match the requested algorithm',
                'DataError');
          }

          handle = importJwkKey(isPublic, keyData);
          break;
        }
        default:
          return undefined;
      }

      if (handle.getAsymmetricKeyType() !== 'rsa') {
        throw lazyDOMException('Invalid key type', 'DataError');
      }

      const {
        modulusLength,
        publicExponent,
      } = handle.keyDetail({ __proto__: null });

      return new InternalCryptoKey(handle, {
        name: algorithm.name,
        modulusLength,
        publicExponent: new Uint8Array(publicExponent),
        hash: algorithm.hash,
      }, getUsagesMask(usagesSet), extractable);
    }

    function rsaSignVerify(key, data, { saltLength }, signature) {
      const mode = signature === undefined ? kSignJobModeSign : kSignJobModeVerify;
      const type = mode === kSignJobModeSign ? 'private' : 'public';

      if (getCryptoKeyType(key) !== type)
        throw lazyDOMException(`Key must be a ${type} key`, 'InvalidAccessError');

      const algorithm = getCryptoKeyAlgorithm(key);

      if (algorithm.name === 'RSA-PSS' && !isInt32(saltLength)) {

        if (mode === kSignJobModeVerify)
          return false;

        throw lazyDOMException(
          'The operation failed for an operation-specific reason',
          'OperationError');
      }

      return jobPromise(() => new SignJob(
        kCryptoJobWebCrypto,
        signature === undefined ? kSignJobModeSign : kSignJobModeVerify,
        getCryptoKeyHandle(key),
        undefined,
        undefined,
        undefined,
        undefined,
        data,
        normalizeHashName(algorithm.hash.name),
        saltLength,
        algorithm.name === 'RSA-PSS' ? RSA_PKCS1_PSS_PADDING : undefined,
        undefined,
        undefined,
        signature));
    }

    module.exports = {
      rsaCipher: rsaOaepCipher,
      rsaExportKey,
      rsaImportKey,
      rsaKeyGenerate,
      rsaSignVerify,
    };
  },
}, {});

module.exports = load("internal/crypto/webcrypto");
