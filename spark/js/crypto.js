"use strict";

// node's crypto, over the keys, digests and ciphers of spark:crypto_binding

const internal = require("spark:internal");
require("spark:crypto_binding");
require("spark:crypto_jobs");

const load = internal.port(require, {
  "crypto": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectDefineProperties,
      ObjectDefineProperty,
    } = primordials;

    const {
      assertCrypto,
      deprecate,
    } = require('internal/util');
    assertCrypto();

    const {
      ERR_CRYPTO_FIPS_FORCED,
      ERR_WORKER_UNSUPPORTED_OPERATION,
    } = require('internal/errors').codes;
    const constants = internalBinding('constants').crypto;
    const { getOptionValue } = require('internal/options');
    const {
      getFipsCrypto,
      setFipsCrypto,
      timingSafeEqual,
    } = internalBinding('crypto');
    const {
      checkPrime,
      checkPrimeSync,
      generatePrime,
      generatePrimeSync,
      randomBytes,
      randomFill,
      randomFillSync,
      randomInt,
      randomUUID,
      randomUUIDv7,
    } = require('internal/crypto/random');
    const {
      argon2,
      argon2Sync,
    } = require('internal/crypto/argon2');
    const {
      pbkdf2,
      pbkdf2Sync,
    } = require('internal/crypto/pbkdf2');
    const {
      scrypt,
      scryptSync,
    } = require('internal/crypto/scrypt');
    const {
      hkdf,
      hkdfSync,
    } = require('internal/crypto/hkdf');
    const {
      generateKeyPair,
      generateKeyPairSync,
      generateKey,
      generateKeySync,
    } = require('internal/crypto/keygen');
    const {
      createSecretKey,
      createPublicKey,
      createPrivateKey,
      parsePKCS12,
      KeyObject,
    } = require('internal/crypto/keys');
    const {
      DiffieHellman,
      DiffieHellmanGroup,
      ECDH,
      diffieHellman,
    } = require('internal/crypto/diffiehellman');
    const {
      Cipheriv,
      Decipheriv,
      privateDecrypt,
      privateEncrypt,
      publicDecrypt,
      publicEncrypt,
      getCipherInfo,
    } = require('internal/crypto/cipher');
    const {
      Sign,
      signOneShot,
      Verify,
      verifyOneShot,
    } = require('internal/crypto/sig');
    const {
      Hash,
      Hmac,
      hash,
    } = require('internal/crypto/hash');
    const {
      Mac,
    } = require('internal/crypto/provider_mac');
    const {
      getCiphers,
      getCurves,
      getHashes,
      getMacs,
      setEngine,
      secureHeapUsed,
    } = require('internal/crypto/util');
    const Certificate = require('internal/crypto/certificate');
    const {
      encapsulate,
      decapsulate,
    } = require('internal/crypto/kem');

    let webcrypto;
    function lazyWebCrypto() {
      webcrypto ??= require('internal/crypto/webcrypto');
      return webcrypto;
    }

    let ownsProcessState;
    function lazyOwnsProcessState() {
      ownsProcessState ??= require('internal/worker').ownsProcessState;
      return ownsProcessState;
    }

    function createHash(algorithm, options) {
      return new Hash(algorithm, options);
    }

    function createCipheriv(cipher, key, iv, options) {
      return new Cipheriv(cipher, key, iv, options);
    }

    function createDecipheriv(cipher, key, iv, options) {
      return new Decipheriv(cipher, key, iv, options);
    }

    function createDiffieHellman(sizeOrKey, keyEncoding, generator, genEncoding) {
      return new DiffieHellman(sizeOrKey, keyEncoding, generator, genEncoding);
    }

    function createDiffieHellmanGroup(name) {
      return new DiffieHellmanGroup(name);
    }

    function createECDH(curve) {
      return new ECDH(curve);
    }

    function createHmac(hmac, key, options) {
      return new Hmac(hmac, key, options);
    }

    function createMac(algorithm, key, options) {
      return new Mac(algorithm, key, options);
    }

    function createSign(algorithm, options) {
      return new Sign(algorithm, options);
    }

    function createVerify(algorithm, options) {
      return new Verify(algorithm, options);
    }

    module.exports = {

      argon2,
      argon2Sync,
      checkPrime,
      checkPrimeSync,
      createCipheriv,
      createDecipheriv,
      createDiffieHellman,
      createDiffieHellmanGroup,
      createECDH,
      createHash,
      createHmac,
      createMac,
      createPrivateKey,
      createPublicKey,
      createSecretKey,
      createSign,
      createVerify,
      diffieHellman,
      generatePrime,
      generatePrimeSync,
      getCiphers,
      getCipherInfo,
      getCurves,
      getDiffieHellman: createDiffieHellmanGroup,
      getHashes,
      getMacs,
      hkdf,
      hkdfSync,
      parsePKCS12,
      pbkdf2,
      pbkdf2Sync,
      generateKeyPair,
      generateKeyPairSync,
      generateKey,
      generateKeySync,
      privateDecrypt,
      privateEncrypt,
      publicDecrypt,
      publicEncrypt,
      randomBytes,
      randomFill,
      randomFillSync,
      randomInt,
      randomUUID,
      randomUUIDv7,
      scrypt,
      scryptSync,
      sign: signOneShot,
      setEngine,
      timingSafeEqual,
      getFips,
      setFips,
      verify: verifyOneShot,
      hash,
      encapsulate,
      decapsulate,

      Certificate,
      Cipheriv,
      Decipheriv,
      DiffieHellman,
      DiffieHellmanGroup,
      ECDH,
      Hash: deprecate(Hash, 'crypto.Hash constructor is deprecated.', 'DEP0179'),
      Hmac: deprecate(Hmac, 'crypto.Hmac constructor is deprecated.', 'DEP0181'),
      KeyObject,
      Sign,
      Verify,
      get X509Certificate() { return require('internal/crypto/x509').X509Certificate; },
      secureHeapUsed,
    };

    function getFips() {
      return getOptionValue('--force-fips') ? 1 : getFipsCrypto();
    }

    function setFips(val) {
      if (getOptionValue('--force-fips')) {
        if (val) return;
        throw new ERR_CRYPTO_FIPS_FORCED();
      } else {
        if (!lazyOwnsProcessState()) {
          throw new ERR_WORKER_UNSUPPORTED_OPERATION('Calling crypto.setFips()');
        }
        setFipsCrypto(val);
      }
    }

    function getRandomValues(array) {
      return lazyWebCrypto().crypto.getRandomValues(array);
    }

    ObjectDefineProperty(constants, 'defaultCipherList', {
      __proto__: null,
      get() {
        const value = getOptionValue('--tls-cipher-list');
        ObjectDefineProperty(this, 'defaultCipherList', {
          __proto__: null,
          writable: true,
          configurable: true,
          enumerable: true,
          value,
        });
        return value;
      },
      set(val) {
        ObjectDefineProperty(this, 'defaultCipherList', {
          __proto__: null,
          writable: true,
          configurable: true,
          enumerable: true,
          value: val,
        });
      },
      configurable: true,
      enumerable: true,
    });

    function getRandomBytesAlias(key) {
      return {
        enumerable: false,
        configurable: true,
        get() {
          let value;
          if (getOptionValue('--pending-deprecation')) {
            value = deprecate(
              randomBytes,
              `crypto.${key} is deprecated.`,
              'DEP0115');
          } else {
            value = randomBytes;
          }
          ObjectDefineProperty(
            this,
            key,
            {
              __proto__: null,
              enumerable: false,
              configurable: true,
              writable: true,
              value: value,
            },
          );
          return value;
        },
        set(value) {
          ObjectDefineProperty(
            this,
            key,
            {
              __proto__: null,
              enumerable: true,
              configurable: true,
              writable: true,
              value,
            },
          );
        },
      };
    }

    ObjectDefineProperties(module.exports, {
      fips: {
        __proto__: null,
        get: deprecate(getFips, 'The crypto.fips is deprecated. ' +
          'Please use crypto.getFips()', 'DEP0093'),
        set: deprecate(setFips, 'The crypto.fips is deprecated. ' +
          'Please use crypto.setFips()', 'DEP0093'),
      },
      constants: {
        __proto__: null,
        configurable: false,
        enumerable: true,
        value: constants,
      },

      webcrypto: {
        __proto__: null,
        configurable: false,
        enumerable: true,
        get() { return lazyWebCrypto().crypto; },
        set: undefined,
      },

      subtle: {
        __proto__: null,
        configurable: false,
        enumerable: true,
        get() { return lazyWebCrypto().crypto.subtle; },
        set: undefined,
      },

      getRandomValues: {
        __proto__: null,
        configurable: false,
        enumerable: true,
        get: () => getRandomValues,
        set: undefined,
      },

      prng: getRandomBytesAlias('prng'),
      pseudoRandomBytes: getRandomBytesAlias('pseudoRandomBytes'),
      rng: getRandomBytesAlias('rng'),
    });
  },

  "internal/crypto/argon2": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeCall,
      MathPow,
      Uint8Array,
    } = primordials;

    const { Buffer } = require('buffer');

    const {
      Argon2Job,
      kCryptoJobAsync,
      kCryptoJobSync,
      kCryptoJobWebCrypto,
      kTypeArgon2d,
      kTypeArgon2i,
      kTypeArgon2id,
    } = internalBinding('crypto');

    const {
      lazyDOMException,
    } = require('internal/util');

    const {
      getCryptoKeyHandle,
    } = require('internal/crypto/keys');

    const {
      getArrayBufferOrView,
      jobPromise,
      validateAlgorithm,
    } = require('internal/crypto/util');

    const {
      validateString,
      validateFunction,
      validateInteger,
      validateObject,
      validateOneOf,
      validateUint32,
    } = require('internal/validators');

    const {
      codes: {
        ERR_CRYPTO_ARGON2_NOT_SUPPORTED,
      },
    } = require('internal/errors');

    function argon2(algorithm, parameters, callback) {
      parameters = check(algorithm, parameters);

      validateFunction(callback, 'callback');

      const job = new Argon2Job(
        kCryptoJobAsync,
        parameters.message,
        parameters.nonce,
        parameters.parallelism,
        parameters.tagLength,
        parameters.memory,
        parameters.passes,
        parameters.secret,
        parameters.associatedData,
        parameters.type);

      job.ondone = (error, result) => {
        if (error !== undefined)
          return FunctionPrototypeCall(callback, job, error);
        const buf = Buffer.from(result);
        return FunctionPrototypeCall(callback, job, null, buf);
      };

      job.run();
    }

    function argon2Sync(algorithm, parameters) {
      parameters = check(algorithm, parameters);

      const job = new Argon2Job(
        kCryptoJobSync,
        parameters.message,
        parameters.nonce,
        parameters.parallelism,
        parameters.tagLength,
        parameters.memory,
        parameters.passes,
        parameters.secret,
        parameters.associatedData,
        parameters.type);

      const { 0: err, 1: result } = job.run();

      if (err !== undefined)
        throw err;

      return Buffer.from(result);
    }

    function check(algorithm, parameters) {
      if (Argon2Job === undefined)
        throw new ERR_CRYPTO_ARGON2_NOT_SUPPORTED();

      validateString(algorithm, 'algorithm');
      validateOneOf(algorithm, 'algorithm', ['argon2d', 'argon2i', 'argon2id']);

      const type = {
        '__proto__': null,
        'argon2d': kTypeArgon2d,
        'argon2i': kTypeArgon2i,
        'argon2id': kTypeArgon2id,
      }[algorithm];

      validateObject(parameters, 'parameters');

      const { parallelism, tagLength, memory, passes } = parameters;
      const MAX_POSITIVE_UINT_32 = MathPow(2, 32) - 1;

      const message = getArrayBufferOrView(parameters.message, 'parameters.message');
      validateInteger(message.byteLength, 'parameters.message.byteLength', 0, MAX_POSITIVE_UINT_32);

      const nonce = getArrayBufferOrView(parameters.nonce, 'parameters.nonce');
      validateInteger(nonce.byteLength, 'parameters.nonce.byteLength', 8, MAX_POSITIVE_UINT_32);

      validateInteger(parallelism, 'parameters.parallelism', 1, MathPow(2, 24) - 1);
      validateInteger(tagLength, 'parameters.tagLength', 4, MAX_POSITIVE_UINT_32);
      validateInteger(memory, 'parameters.memory', 8 * parallelism, MAX_POSITIVE_UINT_32);
      validateUint32(passes, 'parameters.passes', true);

      let secret;
      if (parameters.secret === undefined) {
        secret = new Uint8Array(0);
      } else {
        secret = getArrayBufferOrView(parameters.secret, 'parameters.secret');
        validateInteger(secret.byteLength, 'parameters.secret.byteLength', 0, MAX_POSITIVE_UINT_32);
      }

      let associatedData;
      if (parameters.associatedData === undefined) {
        associatedData = new Uint8Array(0);
      } else {
        associatedData = getArrayBufferOrView(parameters.associatedData, 'parameters.associatedData');
        validateInteger(associatedData.byteLength, 'parameters.associatedData.byteLength', 0, MAX_POSITIVE_UINT_32);
      }

      return { message, nonce, secret, associatedData, tagLength, passes, parallelism, memory, type };
    }

    function validateArgon2DeriveBitsLength(length) {
      if (length === null)
        throw lazyDOMException('length cannot be null', 'OperationError');

      if (length % 8) {
        throw lazyDOMException(
          'length must be a multiple of 8',
          'OperationError');
      }

      if (length < 32) {
        throw lazyDOMException(
          'length must be >= 32',
          'OperationError');
      }
    }

    function argon2DeriveBits(algorithm, baseKey, length) {
      validateArgon2DeriveBitsLength(length);
      validateAlgorithm(algorithm, 'deriveBits');

      const type = {
        '__proto__': null,
        'Argon2d': kTypeArgon2d,
        'Argon2i': kTypeArgon2i,
        'Argon2id': kTypeArgon2id,
      }[algorithm.name];

      return jobPromise(() => new Argon2Job(
        kCryptoJobWebCrypto,
        getCryptoKeyHandle(baseKey),
        algorithm.nonce,
        algorithm.parallelism,
        length / 8,
        algorithm.memory,
        algorithm.passes,
        algorithm.secretValue === undefined ? new Uint8Array() : algorithm.secretValue,
        algorithm.associatedData === undefined ? new Uint8Array() : algorithm.associatedData,
        type));
    }

    module.exports = {
      argon2,
      argon2Sync,
      argon2DeriveBits,
      validateArgon2DeriveBitsLength,
    };
  },

  "internal/crypto/certificate": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      certExportChallenge,
      certExportPublicKey,
      certVerifySpkac,
    } = internalBinding('crypto');

    const {
      getArrayBufferOrView,
    } = require('internal/crypto/util');

    function verifySpkac(spkac, encoding) {
      return certVerifySpkac(
        getArrayBufferOrView(spkac, 'spkac', encoding));
    }

    function exportPublicKey(spkac, encoding) {
      return certExportPublicKey(
        getArrayBufferOrView(spkac, 'spkac', encoding));
    }

    function exportChallenge(spkac, encoding) {
      return certExportChallenge(
        getArrayBufferOrView(spkac, 'spkac', encoding));
    }

    function Certificate() {
      if (!(this instanceof Certificate))
        return new Certificate();
    }

    Certificate.prototype.verifySpkac = verifySpkac;
    Certificate.prototype.exportPublicKey = exportPublicKey;
    Certificate.prototype.exportChallenge = exportChallenge;

    Certificate.exportChallenge = exportChallenge;
    Certificate.exportPublicKey = exportPublicKey;
    Certificate.verifySpkac = verifySpkac;

    module.exports = Certificate;
  },

  "internal/crypto/cipher": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeCall,
      NumberIsInteger,
      ObjectSetPrototypeOf,
    } = primordials;

    const {
      CipherBase,
      privateDecrypt: _privateDecrypt,
      privateEncrypt: _privateEncrypt,
      publicDecrypt: _publicDecrypt,
      publicEncrypt: _publicEncrypt,
      getCipherInfo: _getCipherInfo,
    } = internalBinding('crypto');

    const {
      crypto: {
        RSA_PKCS1_OAEP_PADDING,
        RSA_PKCS1_PADDING,
      },
    } = internalBinding('constants');

    const {
      codes: {
        ERR_CRYPTO_INVALID_STATE,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_UNKNOWN_ENCODING,
      },
    } = require('internal/errors');

    const {
      validateEncoding,
      validateOneOf,
      validateUint32,
      validateObject,
      validateString,
    } = require('internal/validators');

    const {
      preparePrivateKey,
      preparePublicOrPrivateKey,
      prepareSecretKey,
    } = require('internal/crypto/keys');

    const {
      getArrayBufferOrView,
      getStringOption,
      kHandle,
    } = require('internal/crypto/util');

    const {
      isArrayBufferView,
    } = require('internal/util/types');

    const LazyTransform = require('internal/streams/lazy_transform');

    const { normalizeEncoding, kEmptyObject } = require('internal/util');

    const { StringDecoder } = require('string_decoder');

    const kCtsModes = ['CS1', 'CS2', 'CS3'];
    const kXtsStandards = ['GB', 'IEEE'];

    function rsaFunctionFor(method, defaultPadding, keyType) {
      const keyName = keyType === 'private' ? 'privateKey' : undefined;
      return (key, buffer) => {
        const { format, type, data, passphrase, namedCurve } =
          keyType === 'private' ?
            preparePrivateKey(key, keyName) :
            preparePublicOrPrivateKey(key, keyName);
        const padding = key.padding || defaultPadding;
        const { oaepHash, mgf1Hash, encoding } = key;
        let { oaepLabel } = key;
        if (oaepHash !== undefined)
          validateString(oaepHash, 'key.oaepHash');
        if (mgf1Hash !== undefined)
          validateString(mgf1Hash, 'key.mgf1Hash');
        if (oaepLabel !== undefined)
          oaepLabel = getArrayBufferOrView(oaepLabel, 'key.oaepLabel', encoding);
        buffer = getArrayBufferOrView(buffer, 'buffer', encoding);
        return method(data, format, type, passphrase, namedCurve, buffer,
                      padding, oaepHash, oaepLabel, mgf1Hash);
      };
    }

    const publicEncrypt = rsaFunctionFor(_publicEncrypt, RSA_PKCS1_OAEP_PADDING,
                                         'public');
    const publicDecrypt = rsaFunctionFor(_publicDecrypt, RSA_PKCS1_PADDING,
                                         'public');
    const privateEncrypt = rsaFunctionFor(_privateEncrypt, RSA_PKCS1_PADDING,
                                          'private');
    const privateDecrypt = rsaFunctionFor(_privateDecrypt, RSA_PKCS1_OAEP_PADDING,
                                          'private');

    function getDecoder(decoder, encoding) {
      const normalizedEncoding = normalizeEncoding(encoding);
      decoder ||= new StringDecoder(encoding);
      if (decoder.encoding !== normalizedEncoding) {
        if (normalizedEncoding === undefined) {
          throw new ERR_UNKNOWN_ENCODING(encoding);
        }
        throw new ERR_INVALID_ARG_VALUE(
          'outputEncoding',
          encoding,
          `cannot be changed from '${decoder.encoding}'`,
        );
      }
      return decoder;
    }

    function getUIntOption(options, key) {
      let value;
      if (options && (value = options[key]) != null) {
        if (value >>> 0 !== value)
          throw new ERR_INVALID_ARG_VALUE(`options.${key}`, value);

        return value + 0;
      }
      return -1;
    }

    function createCipherBase(cipher, credential, options, isEncrypt, iv) {
      let authTagLength = -1;
      let ctsMode;
      let xtsStandard;
      if (options != null) {
        authTagLength = getUIntOption(options, 'authTagLength');
        ctsMode = getStringOption(options, 'ctsMode') ?? undefined;
        xtsStandard = getStringOption(options, 'xtsStandard') ?? undefined;
        if (ctsMode !== undefined)
          validateOneOf(ctsMode, 'options.ctsMode', kCtsModes);
        if (xtsStandard !== undefined)
          validateOneOf(xtsStandard, 'options.xtsStandard', kXtsStandards);
      }

      if (ctsMode === undefined && xtsStandard === undefined) {
        this[kHandle] = new CipherBase(
          isEncrypt, cipher, credential, iv, authTagLength);
      } else {
        this[kHandle] = new CipherBase(
          isEncrypt,
          cipher,
          credential,
          iv,
          authTagLength,
          ctsMode,
          xtsStandard);
      }
      this._decoder = null;

      FunctionPrototypeCall(LazyTransform, this, options);
    }

    function createCipherWithIV(cipher, key, options, isEncrypt, iv) {
      validateString(cipher, 'cipher');
      const encoding = getStringOption(options, 'encoding');
      key = prepareSecretKey(key, encoding);
      iv = iv === null ? null : getArrayBufferOrView(iv, 'iv');
      FunctionPrototypeCall(createCipherBase, this, cipher, key, options, isEncrypt, iv);
    }

    function _transform(chunk, encoding, callback) {
      this.push(this[kHandle].update(chunk, encoding));
      callback();
    };

    function _flush(callback) {
      try {
        this.push(this[kHandle].final());
      } catch (e) {
        callback(e);
        return;
      }
      callback();
    };

    function update(data, inputEncoding, outputEncoding) {
      if (typeof data === 'string') {
        validateEncoding(data, inputEncoding);
      } else if (!isArrayBufferView(data)) {
        throw new ERR_INVALID_ARG_TYPE(
          'data', ['string', 'Buffer', 'TypedArray', 'DataView'], data);
      }

      const ret = this[kHandle].update(data, inputEncoding);

      if (outputEncoding && outputEncoding !== 'buffer') {
        this._decoder = getDecoder(this._decoder, outputEncoding);
        return this._decoder.write(ret);
      }

      return ret;
    };

    function final(outputEncoding) {
      const ret = this[kHandle].final();

      if (outputEncoding && outputEncoding !== 'buffer') {
        this._decoder = getDecoder(this._decoder, outputEncoding);
        return this._decoder.end(ret);
      }

      return ret;
    };

    function setAutoPadding(ap) {
      if (!this[kHandle].setAutoPadding(!!ap))
        throw new ERR_CRYPTO_INVALID_STATE('setAutoPadding');
      return this;
    };

    function getAuthTag() {
      const ret = this[kHandle].getAuthTag();
      if (ret === undefined)
        throw new ERR_CRYPTO_INVALID_STATE('getAuthTag');
      return ret;
    };

    function setAuthTag(tagbuf, encoding) {
      tagbuf = getArrayBufferOrView(tagbuf, 'buffer', encoding);
      if (!this[kHandle].setAuthTag(tagbuf))
        throw new ERR_CRYPTO_INVALID_STATE('setAuthTag');
      return this;
    }

    function setAAD(aadbuf, options) {
      const encoding = getStringOption(options, 'encoding');
      const plaintextLength = getUIntOption(options, 'plaintextLength');
      aadbuf = getArrayBufferOrView(aadbuf, 'aadbuf', encoding);
      if (!this[kHandle].setAAD(aadbuf, plaintextLength))
        throw new ERR_CRYPTO_INVALID_STATE('setAAD');
      return this;
    };

    function Cipheriv(cipher, key, iv, options) {
      if (!(this instanceof Cipheriv))
        return new Cipheriv(cipher, key, iv, options);

      FunctionPrototypeCall(createCipherWithIV, this, cipher, key, options, true, iv);
    }

    function addCipherPrototypeFunctions(constructor) {
      constructor.prototype._transform = _transform;
      constructor.prototype._flush = _flush;
      constructor.prototype.update = update;
      constructor.prototype.final = final;
      constructor.prototype.setAutoPadding = setAutoPadding;
      if (constructor === Cipheriv) {
        constructor.prototype.getAuthTag = getAuthTag;
      } else {
        constructor.prototype.setAuthTag = setAuthTag;
      }
      constructor.prototype.setAAD = setAAD;
    }

    ObjectSetPrototypeOf(Cipheriv.prototype, LazyTransform.prototype);
    ObjectSetPrototypeOf(Cipheriv, LazyTransform);
    addCipherPrototypeFunctions(Cipheriv);

    function Decipheriv(cipher, key, iv, options) {
      if (!(this instanceof Decipheriv))
        return new Decipheriv(cipher, key, iv, options);

      FunctionPrototypeCall(createCipherWithIV, this, cipher, key, options, false, iv);
    }

    ObjectSetPrototypeOf(Decipheriv.prototype, LazyTransform.prototype);
    ObjectSetPrototypeOf(Decipheriv, LazyTransform);
    addCipherPrototypeFunctions(Decipheriv);

    const kMinNid = 1;
    const kMaxNid = 2_147_483_647;
    function getCipherInfo(nameOrNid, options = kEmptyObject) {
      validateObject(options, 'options');
      let { keyLength, ivLength } = options;
      if (keyLength !== undefined) {
        validateUint32(keyLength, 'options.keyLength');

        keyLength += 0;
      }
      if (ivLength !== undefined) {
        validateUint32(ivLength, 'options.ivLength');

        ivLength += 0;
      }

      const type = typeof nameOrNid;

      if (type === 'string') {
        if (nameOrNid.length === 0) return undefined;
        return _getCipherInfo(nameOrNid, keyLength, ivLength);
      } else if (type === 'number') {
        if (!NumberIsInteger(nameOrNid) || nameOrNid < kMinNid || nameOrNid > kMaxNid) {
          return undefined;
        }
        return _getCipherInfo(nameOrNid, keyLength, ivLength);
      }

      throw new ERR_INVALID_ARG_TYPE(
        'nameOrNid',
        ['string', 'number'],
        nameOrNid);
    }

    module.exports = {
      Cipheriv,
      Decipheriv,
      privateDecrypt,
      privateEncrypt,
      publicDecrypt,
      publicEncrypt,
      getCipherInfo,
    };
  },

  "internal/crypto/diffiehellman": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayBufferPrototypeGetByteLength,
      FunctionPrototypeCall,
      ObjectDefineProperty,
      SafeSet,
      TypedArrayPrototypeGetBuffer,
    } = primordials;

    const { Buffer } = require('buffer');

    const {
      DHBitsJob,
      DiffieHellman: _DiffieHellman,
      DiffieHellmanGroup: _DiffieHellmanGroup,
      ECDH: _ECDH,
      ECDHConvertKey: _ECDHConvertKey,
      kCryptoJobAsync,
      kCryptoJobSync,
      kCryptoJobWebCrypto,
    } = internalBinding('crypto');

    const {
      codes: {
        ERR_CRYPTO_ECDH_INVALID_FORMAT,
        ERR_CRYPTO_ECDH_INVALID_PUBLIC_KEY,
        ERR_CRYPTO_INCOMPATIBLE_KEY,
        ERR_CRYPTO_INVALID_KEY_OBJECT_TYPE,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
      },
    } = require('internal/errors');

    const {
      validateFunction,
      validateInt32,
      validateObject,
      validateString,
    } = require('internal/validators');

    const {
      isArrayBufferView,
      isAnyArrayBuffer,
    } = require('internal/util/types');

    const {
      deprecate,
      lazyDOMException,
    } = require('internal/util');

    const {
      isKeyObject,
      getCryptoKeyAlgorithm,
      getCryptoKeyHandle,
      getCryptoKeyType,
      getKeyObjectAsymmetricKeyType,
      getKeyObjectType,
      preparePrivateKey,
      preparePublicOrPrivateKey,
    } = require('internal/crypto/keys');

    const {
      getArrayBufferOrView,
      jobPromise,
      jobPromiseThen,
      numBitsToBytes,
      toBuf,
      truncateToBitLength,
      validateAlgorithm,
      kHandle,
    } = require('internal/crypto/util');

    const {
      crypto: {
        POINT_CONVERSION_COMPRESSED,
        POINT_CONVERSION_HYBRID,
        POINT_CONVERSION_UNCOMPRESSED,
      },
    } = internalBinding('constants');

    const DH_GENERATOR = 2;

    function DiffieHellman(sizeOrKey, keyEncoding, generator, genEncoding) {
      if (!(this instanceof DiffieHellman))
        return new DiffieHellman(sizeOrKey, keyEncoding, generator, genEncoding);

      if (typeof sizeOrKey !== 'number' &&
          typeof sizeOrKey !== 'string' &&
          !isArrayBufferView(sizeOrKey) &&
          !isAnyArrayBuffer(sizeOrKey)) {
        throw new ERR_INVALID_ARG_TYPE(
          'sizeOrKey',
          ['number', 'string', 'ArrayBuffer', 'Buffer', 'TypedArray', 'DataView'],
          sizeOrKey,
        );
      }

      if (typeof sizeOrKey === 'number') {
        validateInt32(sizeOrKey, 'sizeOrKey');

        sizeOrKey += 0;
      }

      if (keyEncoding && !Buffer.isEncoding(keyEncoding) &&
          keyEncoding !== 'buffer') {
        genEncoding = generator;
        generator = keyEncoding;
        keyEncoding = false;
      }

      if (typeof sizeOrKey !== 'number')
        sizeOrKey = toBuf(sizeOrKey, keyEncoding);

      if (!generator) {
        generator = DH_GENERATOR;
      } else if (typeof generator === 'number') {
        validateInt32(generator, 'generator');
      } else if (typeof generator === 'string') {
        generator = toBuf(generator, genEncoding);
      } else if (!isArrayBufferView(generator) && !isAnyArrayBuffer(generator)) {
        throw new ERR_INVALID_ARG_TYPE(
          'generator',
          ['number', 'string', 'ArrayBuffer', 'Buffer', 'TypedArray', 'DataView'],
          generator,
        );
      }

      this[kHandle] = new _DiffieHellman(sizeOrKey, generator);
      ObjectDefineProperty(this, 'verifyError', {
        __proto__: null,
        enumerable: true,
        value: this[kHandle].verifyError,
        writable: false,
      });
    }

    function DiffieHellmanGroup(name) {
      if (!(this instanceof DiffieHellmanGroup))
        return new DiffieHellmanGroup(name);
      this[kHandle] = new _DiffieHellmanGroup(name);
      ObjectDefineProperty(this, 'verifyError', {
        __proto__: null,
        enumerable: true,
        value: this[kHandle].verifyError,
        writable: false,
      });
    }

    DiffieHellmanGroup.prototype.generateKeys =
        DiffieHellman.prototype.generateKeys =
        dhGenerateKeys;

    function dhGenerateKeys(encoding) {
      const keys = this[kHandle].generateKeys();
      return encode(keys, encoding);
    }

    DiffieHellmanGroup.prototype.computeSecret =
        DiffieHellman.prototype.computeSecret =
        dhComputeSecret;

    function dhComputeSecret(key, inEnc, outEnc) {
      key = getArrayBufferOrView(key, 'key', inEnc);
      const ret = this[kHandle].computeSecret(key);
      if (typeof ret === 'string')
        throw new ERR_CRYPTO_ECDH_INVALID_PUBLIC_KEY();
      return encode(ret, outEnc);
    }

    DiffieHellmanGroup.prototype.getPrime =
        DiffieHellman.prototype.getPrime =
        dhGetPrime;

    function dhGetPrime(encoding) {
      const prime = this[kHandle].getPrime();
      return encode(prime, encoding);
    }

    DiffieHellmanGroup.prototype.getGenerator =
        DiffieHellman.prototype.getGenerator =
        dhGetGenerator;

    function dhGetGenerator(encoding) {
      const generator = this[kHandle].getGenerator();
      return encode(generator, encoding);
    }

    DiffieHellmanGroup.prototype.getPublicKey =
        DiffieHellman.prototype.getPublicKey =
        dhGetPublicKey;

    function dhGetPublicKey(encoding) {
      const key = this[kHandle].getPublicKey();
      return encode(key, encoding);
    }

    DiffieHellmanGroup.prototype.getPrivateKey =
        DiffieHellman.prototype.getPrivateKey =
        dhGetPrivateKey;

    function dhGetPrivateKey(encoding) {
      const key = this[kHandle].getPrivateKey();
      return encode(key, encoding);
    }

    DiffieHellman.prototype.setPublicKey = function setPublicKey(key, encoding) {
      key = getArrayBufferOrView(key, 'key', encoding);
      this[kHandle].setPublicKey(key);
      return this;
    };

    DiffieHellman.prototype.setPrivateKey = function setPrivateKey(key, encoding) {
      key = getArrayBufferOrView(key, 'key', encoding);
      this[kHandle].setPrivateKey(key);
      return this;
    };

    function ECDH(curve) {
      if (!(this instanceof ECDH))
        return new ECDH(curve);

      validateString(curve, 'curve');
      this[kHandle] = new _ECDH(curve);
    }

    ECDH.prototype.computeSecret = DiffieHellman.prototype.computeSecret;
    ECDH.prototype.setPrivateKey = DiffieHellman.prototype.setPrivateKey;
    ECDH.prototype.setPublicKey = deprecate(DiffieHellman.prototype.setPublicKey,
                                            'ecdh.setPublicKey() is deprecated.',
                                            'DEP0031');
    ECDH.prototype.getPrivateKey = DiffieHellman.prototype.getPrivateKey;

    ECDH.prototype.generateKeys = function generateKeys(encoding, format) {
      this[kHandle].generateKeys();

      return this.getPublicKey(encoding, format);
    };

    ECDH.prototype.getPublicKey = function getPublicKey(encoding, format) {
      const f = getFormat(format);
      const key = this[kHandle].getPublicKey(f);
      return encode(key, encoding);
    };

    ECDH.convertKey = function convertKey(key, curve, inEnc, outEnc, format) {
      validateString(curve, 'curve');
      key = getArrayBufferOrView(key, 'key', inEnc);
      const f = getFormat(format);
      const convertedKey = _ECDHConvertKey(key, curve, f);
      return encode(convertedKey, outEnc);
    };

    function encode(buffer, encoding) {
      if (encoding && encoding !== 'buffer')
        buffer = buffer.toString(encoding);
      return buffer;
    }

    function getFormat(format) {
      if (format) {
        if (format === 'compressed')
          return POINT_CONVERSION_COMPRESSED;
        if (format === 'hybrid')
          return POINT_CONVERSION_HYBRID;
        if (format !== 'uncompressed')
          throw new ERR_CRYPTO_ECDH_INVALID_FORMAT(format);
      }
      return POINT_CONVERSION_UNCOMPRESSED;
    }

    const dhEnabledKeyTypes = new SafeSet(['dh', 'ec', 'x448', 'x25519']);

    function diffieHellman(options, callback) {
      validateObject(options, 'options');

      if (callback !== undefined)
        validateFunction(callback, 'callback');

      const { privateKey, publicKey } = options;

      if (privateKey == null)
        throw new ERR_INVALID_ARG_VALUE('options.privateKey', privateKey);

      if (publicKey == null)
        throw new ERR_INVALID_ARG_VALUE('options.publicKey', publicKey);

      if (isKeyObject(privateKey)) {
        const type = getKeyObjectType(privateKey);
        if (type !== 'private')
          throw new ERR_CRYPTO_INVALID_KEY_OBJECT_TYPE(type, 'private');
      }

      if (isKeyObject(publicKey)) {
        const type = getKeyObjectType(publicKey);
        if (type !== 'public' && type !== 'private') {
          throw new ERR_CRYPTO_INVALID_KEY_OBJECT_TYPE(type,
                                                       'private or public');
        }
      }

      if (isKeyObject(privateKey) && isKeyObject(publicKey)) {
        const privateType = getKeyObjectAsymmetricKeyType(privateKey);
        const publicType = getKeyObjectAsymmetricKeyType(publicKey);
        if (privateType !== publicType || !dhEnabledKeyTypes.has(privateType)) {
          throw new ERR_CRYPTO_INCOMPATIBLE_KEY('key types for Diffie-Hellman',
                                                `${privateType} and ${publicType}`);
        }
      }

      const {
        data: pubData,
        format: pubFormat,
        type: pubType,
        passphrase: pubPassphrase,
        namedCurve: pubNamedCurve,
      } = preparePublicOrPrivateKey(publicKey, 'options.publicKey');

      const {
        data: privData,
        format: privFormat,
        type: privType,
        passphrase: privPassphrase,
        namedCurve: privNamedCurve,
      } = preparePrivateKey(privateKey, 'options.privateKey');

      const job = new DHBitsJob(
        callback ? kCryptoJobAsync : kCryptoJobSync,
        pubData,
        pubFormat,
        pubType,
        pubPassphrase,
        pubNamedCurve,
        privData,
        privFormat,
        privType,
        privPassphrase,
        privNamedCurve);

      if (!callback) {
        const { 0: err, 1: secret } = job.run();
        if (err !== undefined)
          throw err;

        return Buffer.from(secret);
      }

      job.ondone = (error, secret) => {
        if (error) return FunctionPrototypeCall(callback, job, error);
        FunctionPrototypeCall(callback, job, null, Buffer.from(secret));
      };
      job.run();
    }

    function ecdhDeriveBits(algorithm, baseKey, length) {
      validateAlgorithm(algorithm, 'deriveBits');
      const { 'public': key } = algorithm;

      if (getCryptoKeyType(baseKey) !== 'private') {
        throw lazyDOMException(
          'baseKey must be a private key', 'InvalidAccessError');
      }

      const keyAlgorithm = getCryptoKeyAlgorithm(key);
      const baseKeyAlgorithm = getCryptoKeyAlgorithm(baseKey);
      if (keyAlgorithm.name !== baseKeyAlgorithm.name) {
        throw lazyDOMException(
          'The public and private keys must be of the same type',
          'InvalidAccessError');
      }

      if (
        keyAlgorithm.name === 'ECDH' &&
        keyAlgorithm.namedCurve !== baseKeyAlgorithm.namedCurve
      ) {
        throw lazyDOMException('Named curve mismatch', 'InvalidAccessError');
      }

      const bits = jobPromise(() => new DHBitsJob(
        kCryptoJobWebCrypto,
        getCryptoKeyHandle(key),
        undefined,
        undefined,
        undefined,
        undefined,
        getCryptoKeyHandle(baseKey),
        undefined,
        undefined,
        undefined,
        undefined));

      if (length === null)
        return bits;

      return jobPromiseThen(bits, (bits) => {
        const sliceLength = numBitsToBytes(length);

        const byteLength = ArrayBufferPrototypeGetByteLength(bits);

        if (byteLength < sliceLength)
          throw lazyDOMException('derived bit length is too small', 'OperationError');

        if (length % 8 === 0 && byteLength === sliceLength)
          return bits;

        return TypedArrayPrototypeGetBuffer(truncateToBitLength(length, bits));
      });
    }

    module.exports = {
      DiffieHellman,
      DiffieHellmanGroup,
      ECDH,
      diffieHellman,
      ecdhDeriveBits,
    };
  },

  "internal/crypto/hash": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeCall,
      ObjectSetPrototypeOf,
      StringPrototypeReplace,
      StringPrototypeToLowerCase,
      Symbol,
      TypedArrayPrototypeIncludes,
    } = primordials;

    const {
      Hash: _Hash,
      HashJob,
      Hmac: _Hmac,
      kCryptoJobWebCrypto,
      oneShotDigest,
      TurboShakeJob,
      KangarooTwelveJob,
    } = internalBinding('crypto');

    const {
      getStringOption,
      jobPromise,
      normalizeHashName,
      validateAlgorithm,
      validateMaxBufferLength,
      kHandle,
      getCachedHashId,
      getHashCache,
      getArrayBufferOrView,
      getBufferSourceBytes,
      getOptionalByteLength,
    } = require('internal/crypto/util');

    const {
      prepareSecretKey,
    } = require('internal/crypto/keys');

    const {
      normalizeEncoding,
      encodingsMap,
      getDeprecationWarningEmitter,
    } = require('internal/util');

    const {
      Buffer,
    } = require('buffer');

    const {
      codes: {
        ERR_CRYPTO_HASH_FINALIZED,
        ERR_CRYPTO_HASH_UPDATE_FAILED,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
      },
    } = require('internal/errors');

    const {
      validateEncoding,
      validateString,
      validateObject,
      validateUint32,
    } = require('internal/validators');

    const {
      isArrayBufferView,
    } = require('internal/util/types');

    const LazyTransform = require('internal/streams/lazy_transform');

    const kState = Symbol('kState');
    const kFinalized = Symbol('kFinalized');

    function normalizeAlgorithm(name) {
      return StringPrototypeReplace(StringPrototypeToLowerCase(name), '-', '');
    }

    const maybeEmitDeprecationWarning = getDeprecationWarningEmitter(
      'DEP0198',
      'Creating SHAKE128/256 digests without an explicit options.outputLength is deprecated.',
      undefined,
      false,
      (algorithm) => {
        const normalized = normalizeAlgorithm(algorithm);
        return normalized === 'shake128' || normalized === 'shake256';
      },
    );

    function normalizeCShakeParameter(value, name) {
      if (value === undefined) return undefined;

      value = getArrayBufferOrView(value, name);
      if (TypedArrayPrototypeIncludes(getBufferSourceBytes(value), 0)) {
        throw new ERR_INVALID_ARG_VALUE(
          name, value, 'must not contain NUL bytes');
      }
      return value;
    }

    function Hash(algorithm, options) {
      if (!new.target)
        return new Hash(algorithm, options);
      const isCopy = algorithm instanceof _Hash;
      if (!isCopy)
        validateString(algorithm, 'algorithm');
      let xofLen = typeof options === 'object' && options !== null ?
        options.outputLength : undefined;
      if (xofLen !== undefined) {
        validateUint32(xofLen, 'options.outputLength');

        xofLen += 0;
      }
      let functionName;
      let customization;
      if (!isCopy && options !== undefined && options !== null) {
        const functionNameOption = options.functionName;
        if (functionNameOption !== undefined) {
          functionName = normalizeCShakeParameter(
            functionNameOption, 'options.functionName');
        }
        const customizationOption = options.customization;
        if (customizationOption !== undefined) {
          customization = normalizeCShakeParameter(
            customizationOption, 'options.customization');
        }
      }

      const algorithmId = isCopy ? -1 : getCachedHashId(algorithm);
      if (functionName === undefined && customization === undefined) {
        this[kHandle] = new _Hash(
          algorithm, xofLen, algorithmId, getHashCache());
      } else {
        this[kHandle] = new _Hash(
          algorithm,
          xofLen,
          algorithmId,
          getHashCache(),
          functionName,
          customization,
        );
      }
      this[kState] = {
        [kFinalized]: false,
      };
      if (!isCopy && xofLen === undefined) {
        maybeEmitDeprecationWarning(algorithm);
      }
      FunctionPrototypeCall(LazyTransform, this, options);
    }

    ObjectSetPrototypeOf(Hash.prototype, LazyTransform.prototype);
    ObjectSetPrototypeOf(Hash, LazyTransform);

    Hash.prototype.copy = function copy(options) {
      const state = this[kState];
      if (state[kFinalized])
        throw new ERR_CRYPTO_HASH_FINALIZED();

      return new Hash(this[kHandle], options);
    };

    Hash.prototype._transform = function _transform(chunk, encoding, callback) {
      if (!this[kHandle].update(chunk, encoding))
        return callback(new ERR_CRYPTO_HASH_UPDATE_FAILED());
      callback();
    };

    Hash.prototype._flush = function _flush(callback) {
      this.push(this[kHandle].digest());
      callback();
    };

    Hash.prototype.update = function update(data, encoding) {
      const state = this[kState];
      if (state[kFinalized])
        throw new ERR_CRYPTO_HASH_FINALIZED();

      if (typeof data === 'string') {
        validateEncoding(data, encoding);
      } else if (!isArrayBufferView(data)) {
        throw new ERR_INVALID_ARG_TYPE(
          'data', ['string', 'Buffer', 'TypedArray', 'DataView'], data);
      }

      if (!this[kHandle].update(data, encoding))
        throw new ERR_CRYPTO_HASH_UPDATE_FAILED();
      return this;
    };

    Hash.prototype.digest = function digest(outputEncoding) {
      const state = this[kState];
      if (state[kFinalized])
        throw new ERR_CRYPTO_HASH_FINALIZED();

      const ret = this[kHandle].digest(outputEncoding && `${outputEncoding}`);
      state[kFinalized] = true;
      return ret;
    };

    function Hmac(hmac, key, options) {
      if (!(this instanceof Hmac))
        return new Hmac(hmac, key, options);
      validateString(hmac, 'hmac');
      const encoding = getStringOption(options, 'encoding');
      key = prepareSecretKey(key, encoding);
      this[kHandle] = new _Hmac();
      this[kHandle].init(hmac, key);
      this[kState] = {
        [kFinalized]: false,
      };
      FunctionPrototypeCall(LazyTransform, this, options);
    }

    ObjectSetPrototypeOf(Hmac.prototype, LazyTransform.prototype);
    ObjectSetPrototypeOf(Hmac, LazyTransform);

    Hmac.prototype.update = Hash.prototype.update;

    Hmac.prototype.digest = function digest(outputEncoding) {
      const state = this[kState];

      if (state[kFinalized]) {
        const buf = Buffer.from('');
        if (outputEncoding && outputEncoding !== 'buffer')
          return buf.toString(outputEncoding);
        return buf;
      }

      const ret = this[kHandle].digest(outputEncoding && `${outputEncoding}`);
      state[kFinalized] = true;
      return ret;
    };

    Hmac.prototype._flush = function _flush(callback) {
      this.push(this[kHandle].digest());
      this[kState][kFinalized] = true;

      callback();
    };
    Hmac.prototype._transform = Hash.prototype._transform;

    function asyncDigest(algorithm, data) {
      validateMaxBufferLength(data, 'data');
      validateAlgorithm(algorithm, 'digest');

      switch (algorithm.name) {
        case 'SHA-1':

        case 'SHA-256':

        case 'SHA-384':

        case 'SHA-512':

        case 'SHA3-256':

        case 'SHA3-384':

        case 'SHA3-512':
          return jobPromise(() => new HashJob(
            kCryptoJobWebCrypto,
            normalizeHashName(algorithm.name),
            data));
        case 'cSHAKE128':

        case 'cSHAKE256': {
          const outputLength = algorithm.outputLength;
          if (getOptionalByteLength(algorithm.functionName) ||
              getOptionalByteLength(algorithm.customization)) {
            return jobPromise(() => new HashJob(
              kCryptoJobWebCrypto,
              StringPrototypeToLowerCase(algorithm.name),
              data,
              outputLength,
              algorithm.functionName,
              algorithm.customization));
          }

          return jobPromise(() => new HashJob(
            kCryptoJobWebCrypto,
            normalizeHashName(algorithm.name),
            data,
            outputLength));
        }
        case 'TurboSHAKE128':

        case 'TurboSHAKE256':
          return jobPromise(() => new TurboShakeJob(
            kCryptoJobWebCrypto,
            algorithm.name,
            algorithm.domainSeparation ?? 0x1f,
            algorithm.outputLength / 8,
            data));
        case 'KT128':

        case 'KT256':
          return jobPromise(() => new KangarooTwelveJob(
            kCryptoJobWebCrypto,
            algorithm.name,
            algorithm.customization,
            algorithm.outputLength / 8,
            data));

        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }

      }
    }

    function hash(algorithm, input, options) {
      validateString(algorithm, 'algorithm');
      if (typeof input !== 'string' && !isArrayBufferView(input)) {
        throw new ERR_INVALID_ARG_TYPE('input', ['Buffer', 'TypedArray', 'DataView', 'string'], input);
      }
      if (options === undefined) {
        maybeEmitDeprecationWarning(algorithm);
        return oneShotDigest(algorithm, getCachedHashId(algorithm), getHashCache(),
                             input, 'hex', encodingsMap.hex, undefined);
      }
      let outputEncoding;
      let outputLength;
      let functionName;
      let customization;

      if (typeof options === 'string') {
        outputEncoding = options;
      } else if (options !== undefined) {
        validateObject(options, 'options');
        outputLength = options.outputLength;
        outputEncoding = options.outputEncoding;
        const functionNameOption = options.functionName;
        if (functionNameOption !== undefined) {
          functionName = normalizeCShakeParameter(
            functionNameOption, 'options.functionName');
        }
        const customizationOption = options.customization;
        if (customizationOption !== undefined) {
          customization = normalizeCShakeParameter(
            customizationOption, 'options.customization');
        }
      }

      outputEncoding ??= 'hex';

      let normalized = outputEncoding;

      if (normalized !== 'hex') {
        validateString(outputEncoding, 'outputEncoding');
        normalized = normalizeEncoding(outputEncoding);

        if (normalized === undefined) {

          if (StringPrototypeToLowerCase(outputEncoding) === 'buffer') {
            normalized = 'buffer';
          } else {
            throw new ERR_INVALID_ARG_VALUE('outputEncoding', outputEncoding);
          }
        }
      }

      if (outputLength !== undefined) {
        validateUint32(outputLength, 'outputLength');

        outputLength += 0;
      }

      if (outputLength === undefined) {
        maybeEmitDeprecationWarning(algorithm);
      }

      if (functionName === undefined && customization === undefined) {
        return oneShotDigest(algorithm, getCachedHashId(algorithm), getHashCache(),
                             input, normalized, encodingsMap[normalized], outputLength);
      }
      return oneShotDigest(algorithm, getCachedHashId(algorithm), getHashCache(),
                           input, normalized, encodingsMap[normalized], outputLength,
                           functionName, customization);
    }

    module.exports = {
      Hash,
      Hmac,
      asyncDigest,
      hash,
    };
  },

  "internal/crypto/hashnames": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectKeys,
      ObjectSetPrototypeOf,
    } = primordials;

    const kHashContextNode = 1;
    const kHashContextWebCrypto = 2;
    const kHashContextJwkRsa = 3;
    const kHashContextJwkRsaPss = 4;
    const kHashContextJwkRsaOaep = 5;
    const kHashContextJwkHmac = 6;

    const kHashNames = {
      'sha1': {
        [kHashContextNode]: 'sha1',
        [kHashContextWebCrypto]: 'SHA-1',
        [kHashContextJwkRsa]: 'RS1',
        [kHashContextJwkRsaPss]: 'PS1',
        [kHashContextJwkRsaOaep]: 'RSA-OAEP',
        [kHashContextJwkHmac]: 'HS1',
      },
      'sha256': {
        [kHashContextNode]: 'sha256',
        [kHashContextWebCrypto]: 'SHA-256',
        [kHashContextJwkRsa]: 'RS256',
        [kHashContextJwkRsaPss]: 'PS256',
        [kHashContextJwkRsaOaep]: 'RSA-OAEP-256',
        [kHashContextJwkHmac]: 'HS256',
      },
      'sha384': {
        [kHashContextNode]: 'sha384',
        [kHashContextWebCrypto]: 'SHA-384',
        [kHashContextJwkRsa]: 'RS384',
        [kHashContextJwkRsaPss]: 'PS384',
        [kHashContextJwkRsaOaep]: 'RSA-OAEP-384',
        [kHashContextJwkHmac]: 'HS384',
      },
      'sha512': {
        [kHashContextNode]: 'sha512',
        [kHashContextWebCrypto]: 'SHA-512',
        [kHashContextJwkRsa]: 'RS512',
        [kHashContextJwkRsaPss]: 'PS512',
        [kHashContextJwkRsaOaep]: 'RSA-OAEP-512',
        [kHashContextJwkHmac]: 'HS512',
      },
      'shake128': {
        [kHashContextNode]: 'shake128',
        [kHashContextWebCrypto]: 'cSHAKE128',
      },
      'shake256': {
        [kHashContextNode]: 'shake256',
        [kHashContextWebCrypto]: 'cSHAKE256',
      },
      'sha3-256': {
        [kHashContextNode]: 'sha3-256',
        [kHashContextWebCrypto]: 'SHA3-256',
      },
      'sha3-384': {
        [kHashContextNode]: 'sha3-384',
        [kHashContextWebCrypto]: 'SHA3-384',
      },
      'sha3-512': {
        [kHashContextNode]: 'sha3-512',
        [kHashContextWebCrypto]: 'SHA3-512',
      },
    };

    ObjectSetPrototypeOf(kHashNames, null);

    {

      const keys = ObjectKeys(kHashNames);
      for (let n = 0; n < keys.length; n++) {
        const entry = kHashNames[keys[n]];
        ObjectSetPrototypeOf(entry, null);
        const contexts = ObjectKeys(entry);
        for (let i = 0; i < contexts.length; i++) {
          const alias = entry[contexts[i]];
          if (kHashNames[alias] === undefined)
            kHashNames[alias] = entry;
        }
      }
    }

    function normalizeHashName(name, context = kHashContextNode) {
      return kHashNames[name]?.[context];
    }

    normalizeHashName.kContextNode = kHashContextNode;
    normalizeHashName.kContextWebCrypto = kHashContextWebCrypto;
    normalizeHashName.kContextJwkRsa = kHashContextJwkRsa;
    normalizeHashName.kContextJwkRsaPss = kHashContextJwkRsaPss;
    normalizeHashName.kContextJwkRsaOaep = kHashContextJwkRsaOaep;
    normalizeHashName.kContextJwkHmac = kHashContextJwkHmac;

    module.exports = normalizeHashName;
  },

  "internal/crypto/hkdf": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayBuffer,
      FunctionPrototypeCall,
      PromiseResolve,
      TypedArrayPrototypeGetByteLength,
      Uint8Array,
    } = primordials;

    const {
      HKDFJob,
      kCryptoJobAsync,
      kCryptoJobSync,
      kCryptoJobWebCrypto,
    } = internalBinding('crypto');

    const {
      validateFunction,
      validateInteger,
      validateString,
    } = require('internal/validators');

    const { kMaxLength } = require('buffer');

    const {
      getBufferSourceByteLength,
      jobPromise,
      normalizeHashName,
      toBuf,
      validateByteSource,
      validateAlgorithm,
    } = require('internal/crypto/util');

    const {
      getCryptoKeyHandle,
      isKeyObject,
      prepareSecretKey,
    } = require('internal/crypto/keys');

    const {
      lazyDOMException,
    } = require('internal/util');

    const {
      isAnyArrayBuffer,
      isArrayBufferView,
      isSharedArrayBuffer,
    } = require('internal/util/types');

    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
        ERR_OUT_OF_RANGE,
      },
      hideStackFrames,
    } = require('internal/errors');

    function getByteSourceByteLength(source) {
      if (isSharedArrayBuffer(source)) {
        return TypedArrayPrototypeGetByteLength(new Uint8Array(source));
      }
      return getBufferSourceByteLength(source);
    }

    const validateParameters = hideStackFrames((hash, key, salt, info, length) => {
      validateString.withoutStackTrace(hash, 'digest');
      key = prepareKey(key);
      salt = validateByteSource.withoutStackTrace(salt, 'salt');
      info = validateByteSource.withoutStackTrace(info, 'info');

      validateInteger.withoutStackTrace(length, 'length', 0, kMaxLength);

      length += 0;

      const infoByteLength = getByteSourceByteLength(info);
      if (infoByteLength > 1024) {
        throw new ERR_OUT_OF_RANGE.HideStackFramesError(
          'info',
          'must not contain more than 1024 bytes',
          infoByteLength);
      }

      return {
        hash,
        key,
        salt,
        info,
        length,
      };
    });

    function prepareKey(key) {
      if (isKeyObject(key))
        return prepareSecretKey(key);

      if (isAnyArrayBuffer(key))
        return key;

      key = toBuf(key);

      if (!isArrayBufferView(key)) {
        throw new ERR_INVALID_ARG_TYPE(
          'ikm',
          [
            'string',
            'SecretKeyObject',
            'ArrayBuffer',
            'TypedArray',
            'DataView',
            'Buffer',
          ],
          key);
      }

      return key;
    }

    function createHkdfJob(mode, params) {
      return new HKDFJob(
        mode,
        params.hash,
        params.key,
        params.salt,
        params.info,
        params.length);
    }

    function hkdf(hash, key, salt, info, length, callback) {
      const params = validateParameters(hash, key, salt, info, length);
      validateFunction(callback, 'callback');
      const job = createHkdfJob(kCryptoJobAsync, params);

      job.ondone = (error, bits) => {
        if (error) return FunctionPrototypeCall(callback, job, error);
        FunctionPrototypeCall(callback, job, null, bits);
      };

      job.run();
    }

    function hkdfSync(hash, key, salt, info, length) {
      const params = validateParameters(hash, key, salt, info, length);
      const job = createHkdfJob(kCryptoJobSync, params);
      const { 0: err, 1: bits } = job.run();
      if (err !== undefined)
        throw err;

      return bits;
    }

    function getDigestSizeInBytes(name) {
      switch (name) {
        case 'SHA-1':
          return 20;
        case 'SHA-256':
        case 'SHA3-256':
          return 32;
        case 'SHA-384':
        case 'SHA3-384':
          return 48;
        case 'SHA-512':
        case 'SHA3-512':
          return 64;
      }
    }

    function validateHkdfDeriveBitsLength(length, hash) {
      if (length === null)
        throw lazyDOMException('length cannot be null', 'OperationError');
      if (length % 8) {
        throw lazyDOMException(
          'length must be a multiple of 8',
          'OperationError');
      }
      if (length > 255 * getDigestSizeInBytes(hash.name) * 8) {
        throw lazyDOMException(
          'length exceeds the maximum derived bit length',
          'OperationError');
      }
    }

    function hkdfDeriveBits(algorithm, baseKey, length) {
      const { hash, salt, info } = algorithm;
      validateHkdfDeriveBitsLength(length, hash);
      validateAlgorithm(algorithm, 'deriveBits');

      if (length === 0)
        return PromiseResolve(new ArrayBuffer(0));

      return jobPromise(() => new HKDFJob(
        kCryptoJobWebCrypto,
        normalizeHashName(hash.name),
        getCryptoKeyHandle(baseKey),
        salt,
        info,
        length / 8));
    }

    module.exports = {
      hkdf,
      hkdfSync,
      hkdfDeriveBits,
      validateHkdfDeriveBitsLength,
    };
  },

  "internal/crypto/kem": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeCall,
    } = primordials;

    const {
      codes: {
        ERR_CRYPTO_KEM_NOT_SUPPORTED,
      },
    } = require('internal/errors');

    const {
      validateFunction,
    } = require('internal/validators');

    const {
      kCryptoJobAsync,
      kCryptoJobSync,
      KEMDecapsulateJob,
      KEMEncapsulateJob,
    } = internalBinding('crypto');

    const {
      preparePrivateKey,
      preparePublicOrPrivateKey,
    } = require('internal/crypto/keys');

    const {
      getArrayBufferOrView,
    } = require('internal/crypto/util');

    function encapsulate(key, callback) {
      if (!KEMEncapsulateJob)
        throw new ERR_CRYPTO_KEM_NOT_SUPPORTED();

      if (callback !== undefined)
        validateFunction(callback, 'callback');

      const {
        data: keyData,
        format: keyFormat,
        type: keyType,
        passphrase: keyPassphrase,
        namedCurve: keyNamedCurve,
      } = preparePublicOrPrivateKey(key);

      const job = new KEMEncapsulateJob(
        callback ? kCryptoJobAsync : kCryptoJobSync,
        keyData,
        keyFormat,
        keyType,
        keyPassphrase,
        keyNamedCurve);

      if (!callback) {
        const { 0: err, 1: result } = job.run();
        if (err !== undefined)
          throw err;
        const { 0: sharedKey, 1: ciphertext } = result;
        return { sharedKey, ciphertext };
      }

      job.ondone = (error, result) => {
        if (error) return FunctionPrototypeCall(callback, job, error);
        const { 0: sharedKey, 1: ciphertext } = result;
        FunctionPrototypeCall(callback, job, null, { sharedKey, ciphertext });
      };
      job.run();
    }

    function decapsulate(key, ciphertext, callback) {
      if (!KEMDecapsulateJob)
        throw new ERR_CRYPTO_KEM_NOT_SUPPORTED();

      if (callback !== undefined)
        validateFunction(callback, 'callback');

      const {
        data: keyData,
        format: keyFormat,
        type: keyType,
        passphrase: keyPassphrase,
        namedCurve: keyNamedCurve,
      } = preparePrivateKey(key);

      ciphertext = getArrayBufferOrView(ciphertext, 'ciphertext');

      const job = new KEMDecapsulateJob(
        callback ? kCryptoJobAsync : kCryptoJobSync,
        keyData,
        keyFormat,
        keyType,
        keyPassphrase,
        keyNamedCurve,
        ciphertext);

      if (!callback) {
        const { 0: err, 1: result } = job.run();
        if (err !== undefined)
          throw err;

        return result;
      }

      job.ondone = (error, result) => {
        if (error) return FunctionPrototypeCall(callback, job, error);
        FunctionPrototypeCall(callback, job, null, result);
      };
      job.run();
    }

    module.exports = {
      encapsulate,
      decapsulate,
    };
  },

  "internal/crypto/keygen": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeCall,
      ObjectDefineProperty,
      SafeArrayIterator,
    } = primordials;

    const {
      DhKeyPairGenJob,
      DsaKeyPairGenJob,
      EcKeyPairGenJob,
      NamedKeyPairGenJob,
      RsaKeyPairGenJob,
      SecretKeyGenJob,
      kCryptoJobAsync,
      kCryptoJobSync,
      kKeyVariantRSA_PSS,
      kKeyVariantRSA_SSA_PKCS1_v1_5,
      OPENSSL_EC_NAMED_CURVE,
      OPENSSL_EC_EXPLICIT_CURVE,
    } = internalBinding('crypto');

    const {
      PublicKeyObject,
      PrivateKeyObject,
      SecretKeyObject,
      parsePublicKeyEncoding,
      parsePrivateKeyEncoding,
    } = require('internal/crypto/keys');

    const {
      customPromisifyArgs,
      kEmptyObject,
    } = require('internal/util');

    const {
      validateFunction,
      validateBuffer,
      validateString,
      validateInteger,
      validateObject,
      validateOneOf,
      validateInt32,
      validateUint32,
    } = require('internal/validators');

    const {
      codes: {
        ERR_INCOMPATIBLE_OPTION_PAIR,
        ERR_INVALID_ARG_VALUE,
        ERR_MISSING_OPTION,
      },
    } = require('internal/errors');

    const { isArrayBufferView } = require('internal/util/types');

    function isJwk(obj) {
      return obj != null && obj.kty !== undefined;
    }

    function wrapKey(key, ctor) {
      if (typeof key === 'string' ||
          isArrayBufferView(key) ||
          isJwk(key))
        return key;
      return new ctor(key);
    }

    function generateKeyPair(type, options, callback) {
      if (typeof options === 'function') {
        callback = options;
        options = undefined;
      }
      validateFunction(callback, 'callback');

      const job = createJob(kCryptoJobAsync, type, options);

      job.ondone = (error, result) => {
        if (error) return FunctionPrototypeCall(callback, job, error);

        let { 0: pubkey, 1: privkey } = result;
        pubkey = wrapKey(pubkey, PublicKeyObject);
        privkey = wrapKey(privkey, PrivateKeyObject);
        FunctionPrototypeCall(callback, job, null, pubkey, privkey);
      };

      job.run();
    }

    ObjectDefineProperty(generateKeyPair, customPromisifyArgs, {
      __proto__: null,
      value: ['publicKey', 'privateKey'],
      enumerable: false,
    });

    function generateKeyPairSync(type, options) {
      return handleError(createJob(kCryptoJobSync, type, options).run());
    }

    function handleError(ret) {
      if (ret == null)
        return;

      const { 0: err, 1: keys } = ret;
      if (err !== undefined)
        throw err;

      const { 0: publicKey, 1: privateKey } = keys;

      return {
        publicKey: wrapKey(publicKey, PublicKeyObject),
        privateKey: wrapKey(privateKey, PrivateKeyObject),
      };
    }

    function parseKeyEncoding(keyType, options = kEmptyObject) {
      const { publicKeyEncoding, privateKeyEncoding } = options;

      let publicFormat, publicType;
      if (publicKeyEncoding == null) {
        publicFormat = publicType = undefined;
      } else if (typeof publicKeyEncoding === 'object') {
        ({
          format: publicFormat,
          type: publicType,
        } = parsePublicKeyEncoding(publicKeyEncoding, keyType,
                                   'options.publicKeyEncoding'));
      } else {
        throw new ERR_INVALID_ARG_VALUE('options.publicKeyEncoding',
                                        publicKeyEncoding);
      }

      let privateFormat, privateType, cipher, passphrase;
      if (privateKeyEncoding == null) {
        privateFormat = privateType = undefined;
      } else if (typeof privateKeyEncoding === 'object') {
        ({
          format: privateFormat,
          type: privateType,
          cipher,
          passphrase,
        } = parsePrivateKeyEncoding(privateKeyEncoding, keyType,
                                    'options.privateKeyEncoding'));
      } else {
        throw new ERR_INVALID_ARG_VALUE('options.privateKeyEncoding',
                                        privateKeyEncoding);
      }

      return [
        publicFormat,
        publicType,
        privateFormat,
        privateType,
        cipher,
        passphrase,
      ];
    }

    function createJob(mode, type, options) {
      validateString(type, 'type');

      if (options !== undefined)
        validateObject(options, 'options');

      const encoding = new SafeArrayIterator(parseKeyEncoding(type, options));

      switch (type) {
        case 'rsa':
        case 'rsa-pss':
        {
          validateObject(options, 'options');
          let { modulusLength } = options;
          validateUint32(modulusLength, 'options.modulusLength');

          modulusLength += 0;

          let { publicExponent } = options;
          if (publicExponent == null) {
            publicExponent = 0x10001;
          } else {
            validateUint32(publicExponent, 'options.publicExponent');

            publicExponent += 0;
          }

          if (type === 'rsa') {
            return new RsaKeyPairGenJob(
              mode,
              kKeyVariantRSA_SSA_PKCS1_v1_5,
              modulusLength,
              publicExponent,
              ...encoding);
          }

          const { hashAlgorithm, mgf1HashAlgorithm } = options;
          let { saltLength } = options;

          if (saltLength !== undefined) {
            validateInt32(saltLength, 'options.saltLength', 0);

            saltLength += 0;
          }
          if (hashAlgorithm !== undefined)
            validateString(hashAlgorithm, 'options.hashAlgorithm');
          if (mgf1HashAlgorithm !== undefined)
            validateString(mgf1HashAlgorithm, 'options.mgf1HashAlgorithm');
          if (options.hash !== undefined) {

            throw new ERR_INVALID_ARG_VALUE(
              'options.hash',
              options.hash,
              'is no longer supported',
            );
          }
          if (options.mgf1Hash !== undefined) {

            throw new ERR_INVALID_ARG_VALUE(
              'options.mgf1Hash',
              options.mgf1Hash,
              'is no longer supported',
            );
          }

          return new RsaKeyPairGenJob(
            mode,
            kKeyVariantRSA_PSS,
            modulusLength,
            publicExponent,
            hashAlgorithm,
            mgf1HashAlgorithm,
            saltLength,
            ...encoding);
        }
        case 'dsa':
        {
          validateObject(options, 'options');
          let { modulusLength } = options;
          validateUint32(modulusLength, 'options.modulusLength');

          modulusLength += 0;

          let { divisorLength } = options;
          if (divisorLength == null) {
            divisorLength = -1;
          } else {
            validateInt32(divisorLength, 'options.divisorLength', 0);

            divisorLength += 0;
          }

          return new DsaKeyPairGenJob(
            mode,
            modulusLength,
            divisorLength,
            ...encoding);
        }
        case 'ec':
        {
          validateObject(options, 'options');
          const { namedCurve } = options;
          validateString(namedCurve, 'options.namedCurve');
          let { paramEncoding } = options;
          if (paramEncoding == null || paramEncoding === 'named')
            paramEncoding = OPENSSL_EC_NAMED_CURVE;
          else if (paramEncoding === 'explicit')
            paramEncoding = OPENSSL_EC_EXPLICIT_CURVE;
          else
            throw new ERR_INVALID_ARG_VALUE('options.paramEncoding', paramEncoding);

          return new EcKeyPairGenJob(
            mode,
            namedCurve,
            paramEncoding,
            ...encoding);
        }
        case 'dh':
        {
          validateObject(options, 'options');
          const { group, prime } = options;
          let { primeLength, generator } = options;
          if (group != null) {
            if (prime != null)
              throw new ERR_INCOMPATIBLE_OPTION_PAIR('group', 'prime');
            if (primeLength != null)
              throw new ERR_INCOMPATIBLE_OPTION_PAIR('group', 'primeLength');
            if (generator != null)
              throw new ERR_INCOMPATIBLE_OPTION_PAIR('group', 'generator');

            validateString(group, 'options.group');

            return new DhKeyPairGenJob(mode, group, ...encoding);
          }

          if (prime != null) {
            if (primeLength != null)
              throw new ERR_INCOMPATIBLE_OPTION_PAIR('prime', 'primeLength');

            validateBuffer(prime, 'options.prime');
          } else if (primeLength != null) {
            validateInt32(primeLength, 'options.primeLength', 0);

            primeLength += 0;
          } else {
            throw new ERR_MISSING_OPTION(
              'At least one of the group, prime, or primeLength options');
          }

          if (generator != null) {
            validateInt32(generator, 'options.generator', 0);

            generator += 0;
          }
          return new DhKeyPairGenJob(
            mode,
            prime != null ? prime : primeLength,
            generator == null ? 2 : generator,
            ...encoding);
        }
        default:
          return new NamedKeyPairGenJob(mode, type, ...encoding);
      }
    }

    function generateKeyJob(mode, keyType, options) {
      validateString(keyType, 'type');
      validateObject(options, 'options');
      const { length } = options;
      switch (keyType) {
        case 'hmac':
          validateInteger(length, 'options.length', 8, 2 ** 31 - 1);
          break;
        case 'aes':
          validateOneOf(length, 'options.length', [128, 192, 256]);
          break;
        default:
          throw new ERR_INVALID_ARG_VALUE(
            'type',
            keyType,
            'must be a supported key type');
      }

      return new SecretKeyGenJob(mode, length);
    }

    function handleGenerateKeyError(ret) {
      if (ret === undefined)
        return;

      const { 0: err, 1: key } = ret;
      if (err !== undefined)
        throw err;

      return wrapKey(key, SecretKeyObject);
    }

    function generateKey(type, options, callback) {
      if (typeof options === 'function') {
        callback = options;
        options = undefined;
      }

      validateFunction(callback, 'callback');

      const job = generateKeyJob(kCryptoJobAsync, type, options);

      job.ondone = (error, key) => {
        if (error) return FunctionPrototypeCall(callback, job, error);
        FunctionPrototypeCall(callback, job, null, wrapKey(key, SecretKeyObject));
      };

      handleGenerateKeyError(job.run());
    }

    function generateKeySync(type, options) {
      return handleGenerateKeyError(
        generateKeyJob(kCryptoJobSync, type, options).run());
    }

    module.exports = {
      generateKeyPair,
      generateKeyPairSync,
      generateKey,
      generateKeySync,
    };
  },

  "internal/crypto/keys": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeMap,
      ObjectDefineProperties,
      ObjectPrototypeHasOwnProperty,
      ObjectSetPrototypeOf,
      StringPrototypeIncludes,
      StringPrototypeStartsWith,
      SymbolToStringTag,
      TypedArrayPrototypeIncludes,
      Uint8Array,
    } = primordials;

    const {
      KeyObjectHandle,
      createNativeKeyObjectClass,

      getKeyObjectSlots: nativeGetKeyObjectSlots,
      isKeyObject: isNativeKeyObject,
      createCryptoKeyClass,

      getCryptoKeySlots: nativeGetCryptoKeySlots,
      isCryptoKey: isNativeCryptoKey,
      kKeyTypeSecret,
      kKeyTypePublic,
      kKeyTypePrivate,
      kKeyFormatPEM,
      kKeyFormatDER,
      kKeyFormatJWK,
      kKeyFormatRawPublic,
      kKeyFormatRawPrivate,
      kKeyFormatRawSeed,
      kKeyFormatStore,
      kKeyEncodingPKCS1,
      kKeyEncodingPKCS8,
      kKeyEncodingSPKI,
      kKeyEncodingSEC1,
      parsePKCS12: _parsePKCS12,
    } = internalBinding('crypto');

    const {
      crypto: {
        POINT_CONVERSION_COMPRESSED,
        POINT_CONVERSION_UNCOMPRESSED,
      },
    } = internalBinding('constants');

    const {
      validateObject,
      validateOneOf,
      validateString,
    } = require('internal/validators');

    const {
      codes: {
        ERR_CRYPTO_INCOMPATIBLE_KEY_OPTIONS,
        ERR_CRYPTO_INVALID_KEY_OBJECT_TYPE,
        ERR_ILLEGAL_CONSTRUCTOR,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_THIS,
      },
    } = require('internal/errors');

    const {
      getArrayBufferOrView,
      getBufferSourceBytes,
      bigIntArrayToUnsignedBigInt,
      normalizeAlgorithm,
      hasAnyNotIn,
      getUsagesMask,
      getUsagesFromMask,
      hasUsage,
      toUsagesSet,
    } = require('internal/crypto/util');

    const {
      isAnyArrayBuffer,
      isArrayBufferView,
    } = require('internal/util/types');

    const {
      fileURLToPath,
      getURLHref,
      isURLInstance,
    } = require('internal/url');

    const {
      customInspectSymbol: kInspect,
      getDeprecationWarningEmitter,
      kEnumerableProperty,
      kEmptyObject,
      lazyDOMException,
    } = require('internal/util');

    const { inspect } = require('internal/util/inspect');
    const { Buffer } = require('buffer');

    const emitDEP0203 = getDeprecationWarningEmitter(
      'DEP0203',
      'Passing a CryptoKey to node:crypto functions is deprecated.',
    );

    const maybeEmitDEP0204 = getDeprecationWarningEmitter(
      'DEP0204',
      'Passing a non-extractable CryptoKey to KeyObject.from() is deprecated.',
      undefined,
      false,
      (key) => !getCryptoKeyExtractable(key),
    );

    const kConsumePublic = 0;
    const kConsumePrivate = 1;
    const kCreatePublic = 2;
    const kCreatePrivate = 3;

    const encodingNames = [];
    for (const m of [[kKeyEncodingPKCS1, 'pkcs1'], [kKeyEncodingPKCS8, 'pkcs8'],
                     [kKeyEncodingSPKI, 'spki'], [kKeyEncodingSEC1, 'sec1']])
      encodingNames[m[0]] = m[1];

    let getKeyObjectSlots;
    let isKeyObject;
    let getKeyObjectTypeValue;

    const kKeyObjectSlotType = 0;
    const kKeyObjectSlotHandle = 1;

    const kKeyObjectSlotSymmetricKeySize = 2;
    const kKeyObjectSlotAsymmetricKeyType = 3;
    const kKeyObjectSlotAsymmetricKeyDetails = 4;

    function normalizeKeyDetails(details = kEmptyObject) {
      if (details.publicExponent !== undefined) {
        return {
          __proto__: null,
          ...details,
          publicExponent:
            bigIntArrayToUnsignedBigInt(new Uint8Array(details.publicExponent)),
        };
      }
      return details;
    }

    const {
      0: KeyObject,
      1: SecretKeyObject,
      2: PublicKeyObject,
      3: PrivateKeyObject,
    } = createNativeKeyObjectClass((NativeKeyObject) => {
      let webidl;

      class KeyObject extends NativeKeyObject {
        #slots;

        constructor(type, handle) {
          let keyType;
          switch (type) {
            case 'secret': keyType = kKeyTypeSecret; break;
            case 'public': keyType = kKeyTypePublic; break;
            case 'private': keyType = kKeyTypePrivate; break;
            default: throw new ERR_INVALID_ARG_VALUE('type', type);
          }
          if (typeof handle !== 'object' || !(handle instanceof KeyObjectHandle))
            throw new ERR_INVALID_ARG_TYPE('handle', 'object', handle);

          super(handle);
          this.#slots = keyType;
        }

        get type() {
          return getKeyObjectType(this);
        }

        toCryptoKey(algorithm, extractable, keyUsages) {
          webidl ??= require('internal/crypto/webidl');
          algorithm = normalizeAlgorithm(webidl.converters.AlgorithmIdentifier(algorithm), 'importKey');
          extractable = webidl.converters.boolean(extractable);
          keyUsages = webidl.converters['sequence<KeyUsage>'](keyUsages);

          const type = getKeyObjectType(this);
          const handle = getKeyObjectHandle(this);
          switch (type) {
            case 'secret':
              return toCryptoKeySecret(
                handle,
                algorithm,
                extractable,
                keyUsages);
            case 'public':

            case 'private':
              return toCryptoKey(
                handle,
                algorithm,
                extractable,
                keyUsages);
          }
        }

        static from(key) {
          if (!isCryptoKey(key))
            throw new ERR_INVALID_ARG_TYPE('key', 'CryptoKey', key);
          maybeEmitDEP0204(key);
          if (getCryptoKeySecondaryHandle(key) !== undefined) {
            throw new ERR_INVALID_ARG_VALUE(
              'key',
              key,
              'cannot be represented by a single KeyObject');
          }
          const handle = getCryptoKeyHandle(key);
          switch (getCryptoKeyType(key)) {

            case 'secret': return new SecretKeyObject(handle);
            case 'public': return new PublicKeyObject(handle);
            case 'private': return new PrivateKeyObject(handle);

          }
        }

        equals(otherKeyObject) {
          if (!isKeyObject(otherKeyObject)) {
            throw new ERR_INVALID_ARG_TYPE(
              'otherKeyObject', 'KeyObject', otherKeyObject);
          }

          const slots = getKeyObjectSlots(this);
          const otherSlots = getKeyObjectSlots(otherKeyObject);
          return slots[kKeyObjectSlotType] === otherSlots[kKeyObjectSlotType] &&
            slots[kKeyObjectSlotHandle].equals(
              otherSlots[kKeyObjectSlotHandle]);
        }

        static {
          isKeyObject = (key) => {
            if (key == null || typeof key !== 'object') return false;
            return #slots in key || isNativeKeyObject(key);
          };
          getKeyObjectTypeValue = (key) => {
            if (!key || typeof key !== 'object')
              throw new ERR_INVALID_THIS('KeyObject');
            if (#slots in key) {
              const cached = key.#slots;
              if (typeof cached === 'number') return cached;
              if (cached !== undefined) return cached[kKeyObjectSlotType];
            }
            return getKeyObjectSlots(key)[kKeyObjectSlotType];
          };

          getKeyObjectSlots = (key) => {
            if (!key || typeof key !== 'object')
              throw new ERR_INVALID_THIS('KeyObject');
            if (#slots in key) {
              const cached = key.#slots;
              if (cached !== undefined && typeof cached !== 'number') return cached;
            }
            const slots = nativeGetKeyObjectSlots(key);
            key.#slots = slots;
            return slots;
          };
        }
      }

      ObjectDefineProperties(KeyObject.prototype, {
        [SymbolToStringTag]: {
          __proto__: null,
          configurable: true,
          value: 'KeyObject',
        },
      });

      class SecretKeyObject extends KeyObject {
        constructor(handle) {
          super('secret', handle);
        }

        get symmetricKeySize() {
          return getKeyObjectSymmetricKeySize(this);
        }

        export(options) {
          const handle = getKeyObjectHandle(this);
          if (options !== undefined) {
            validateObject(options, 'options');
            validateOneOf(
              options.format, 'options.format', [undefined, 'buffer', 'jwk']);
            if (options.format === 'jwk') {
              return handle.exportJwk({}, false);
            }
          }
          return handle.export();
        }
      }

      class AsymmetricKeyObject extends KeyObject {
        get asymmetricKeyType() {
          return getKeyObjectAsymmetricKeyType(this);
        }

        get asymmetricKeyDetails() {
          return { ...getKeyObjectAsymmetricKeyDetails(this) };
        }
      }

      class PublicKeyObject extends AsymmetricKeyObject {
        constructor(handle) {
          super('public', handle);
        }

        export(options) {
          switch (options?.format) {
            case 'jwk':
              return getKeyObjectHandle(this).exportJwk({}, false);
            case 'raw-public': {
              const handle = getKeyObjectHandle(this);
              const asymmetricKeyType = getKeyObjectAsymmetricKeyType(this);
              if (asymmetricKeyType === 'ec') {
                const { type = 'uncompressed' } = options;
                validateOneOf(type, 'options.type', ['compressed', 'uncompressed']);
                const form = type === 'compressed' ?
                  POINT_CONVERSION_COMPRESSED : POINT_CONVERSION_UNCOMPRESSED;
                return handle.exportECPublicRaw(form);
              }
              return handle.rawPublicKey();
            }
            default: {
              const asymmetricKeyType = getKeyObjectAsymmetricKeyType(this);
              const handle = getKeyObjectHandle(this);
              const {
                format,
                type,
              } = parsePublicKeyEncoding(options, asymmetricKeyType);
              return handle.export(format, type);
            }
          }
        }
      }

      class PrivateKeyObject extends AsymmetricKeyObject {
        constructor(handle) {
          super('private', handle);
        }

        export(options) {
          if (options?.passphrase !== undefined &&
              options.format !== 'pem' && options.format !== 'der') {
            throw new ERR_CRYPTO_INCOMPATIBLE_KEY_OPTIONS(
              options.format, 'does not support encryption');
          }
          switch (options?.format) {
            case 'jwk':
              return getKeyObjectHandle(this).exportJwk({}, false);
            case 'raw-private': {
              const handle = getKeyObjectHandle(this);
              const asymmetricKeyType = getKeyObjectAsymmetricKeyType(this);
              if (asymmetricKeyType === 'ec') {
                return handle.exportECPrivateRaw();
              }
              return handle.rawPrivateKey();
            }
            case 'raw-seed':
              return getKeyObjectHandle(this).rawSeed();
            default: {
              const asymmetricKeyType = getKeyObjectAsymmetricKeyType(this);
              const handle = getKeyObjectHandle(this);
              const {
                format,
                type,
                cipher,
                passphrase,
              } = parsePrivateKeyEncoding(options, asymmetricKeyType);
              return handle.export(format, type, cipher, passphrase);
            }
          }
        }
      }

      return [KeyObject, SecretKeyObject, PublicKeyObject, PrivateKeyObject];
    });

    function parseKeyFormat(formatStr, defaultFormat, objName) {
      if (formatStr === undefined && defaultFormat !== undefined)
        return defaultFormat;
      else if (formatStr === 'pem')
        return kKeyFormatPEM;
      else if (formatStr === 'der')
        return kKeyFormatDER;
      else if (formatStr === 'jwk')
        return kKeyFormatJWK;
      else if (formatStr === 'raw-public')
        return kKeyFormatRawPublic;
      else if (formatStr === 'raw-private')
        return kKeyFormatRawPrivate;
      else if (formatStr === 'raw-seed')
        return kKeyFormatRawSeed;
      throw new ERR_INVALID_ARG_VALUE(option('format', objName), formatStr);
    }

    function parseKeyType(typeStr, required, keyType, isPublic, objName) {
      if (typeStr === undefined && !required) {
        return undefined;
      } else if (typeStr === 'pkcs1') {
        if (keyType !== undefined && keyType !== 'rsa') {
          throw new ERR_CRYPTO_INCOMPATIBLE_KEY_OPTIONS(
            typeStr, 'can only be used for RSA keys');
        }
        return kKeyEncodingPKCS1;
      } else if (typeStr === 'spki' && isPublic !== false) {
        return kKeyEncodingSPKI;
      } else if (typeStr === 'pkcs8' && isPublic !== true) {
        return kKeyEncodingPKCS8;
      } else if (typeStr === 'sec1' && isPublic !== true) {
        if (keyType !== undefined && keyType !== 'ec') {
          throw new ERR_CRYPTO_INCOMPATIBLE_KEY_OPTIONS(
            typeStr, 'can only be used for EC keys');
        }
        return kKeyEncodingSEC1;
      }

      throw new ERR_INVALID_ARG_VALUE(option('type', objName), typeStr);
    }

    function option(name, prefix) {
      return prefix === undefined ?
        `options.${name}` : `${prefix}.${name}`;
    }

    function parseKeyFormatAndType(enc, keyType, isPublic, objName) {
      const { format: formatStr, type: typeStr } = enc;

      const isInput = keyType === undefined;
      const format = parseKeyFormat(formatStr,
                                    isInput ? kKeyFormatPEM : undefined,
                                    objName);

      if (format === kKeyFormatRawPublic) {
        if (isPublic === false) {
          throw new ERR_INVALID_ARG_VALUE(option('format', objName), 'raw-public');
        }
        let type;
        if (typeStr === undefined || typeStr === 'uncompressed') {
          type = POINT_CONVERSION_UNCOMPRESSED;
        } else if (typeStr === 'compressed') {
          type = POINT_CONVERSION_COMPRESSED;
        } else {
          throw new ERR_INVALID_ARG_VALUE(option('type', objName), typeStr);
        }
        return { format, type };
      }

      if (format === kKeyFormatRawPrivate || format === kKeyFormatRawSeed) {
        if (isPublic === true) {
          throw new ERR_INVALID_ARG_VALUE(
            option('format', objName),
            format === kKeyFormatRawPrivate ? 'raw-private' : 'raw-seed');
        }
        if (typeStr !== undefined) {
          throw new ERR_INVALID_ARG_VALUE(option('type', objName), typeStr);
        }
        return { format };
      }

      const isRequired = (!isInput ||
                          format === kKeyFormatDER) &&
                          format !== kKeyFormatJWK;
      const type = parseKeyType(typeStr,
                                isRequired,
                                keyType,
                                isPublic,
                                objName);
      return { format, type };
    }

    function isStringOrBuffer(val) {
      return typeof val === 'string' ||
             isArrayBufferView(val) ||
             isAnyArrayBuffer(val);
    }

    function encodeKeyString(value, encoding) {
      return Buffer.from(value, encoding === 'buffer' ? 'utf8' : encoding);
    }

    function parseKeyEncoding(enc, keyType, isPublic, objName) {
      validateObject(enc, 'options');

      const isInput = keyType === undefined;

      const {
        format,
        type,
      } = parseKeyFormatAndType(enc, keyType, isPublic, objName);

      let cipher, passphrase, encoding;
      if (isPublic !== true) {
        ({ cipher, passphrase, encoding } = enc);

        if (format === kKeyFormatRawPrivate || format === kKeyFormatRawSeed) {
          if (cipher != null || passphrase !== undefined) {
            throw new ERR_CRYPTO_INCOMPATIBLE_KEY_OPTIONS(
              'raw format', 'does not support encryption');
          }
          return { format, type };
        }

        if (!isInput) {
          if (cipher != null) {
            if (typeof cipher !== 'string')
              throw new ERR_INVALID_ARG_VALUE(option('cipher', objName), cipher);
            if (format === kKeyFormatDER &&
                (type === kKeyEncodingPKCS1 ||
                 type === kKeyEncodingSEC1)) {
              throw new ERR_CRYPTO_INCOMPATIBLE_KEY_OPTIONS(
                encodingNames[type], 'does not support encryption');
            }
          } else if (passphrase !== undefined) {
            throw new ERR_INVALID_ARG_VALUE(
              option('cipher', objName), cipher,
              'is required when a passphrase is specified');
          }
        }

        if ((isInput && passphrase !== undefined &&
             !isStringOrBuffer(passphrase)) ||
            (!isInput && cipher != null && !isStringOrBuffer(passphrase))) {
          throw new ERR_INVALID_ARG_VALUE(option('passphrase', objName),
                                          passphrase);
        }
      }

      if (typeof passphrase === 'string')
        passphrase = encodeKeyString(passphrase, encoding);

      return { format, type, cipher, passphrase };
    }

    function parsePublicKeyEncoding(enc, keyType, objName) {
      return parseKeyEncoding(enc, keyType, keyType ? true : undefined, objName);
    }

    function parsePrivateKeyEncoding(enc, keyType, objName) {
      return parseKeyEncoding(enc, keyType, false, objName);
    }

    function validateAsymmetricKeyType(type, ctx, key) {
      if (ctx === kCreatePrivate) {
        throw new ERR_INVALID_ARG_TYPE(
          'key',
          getKeyTypes({ allowKeyObject: false, allowURL: true }),
          key,
        );
      }

      if (type !== kKeyTypePrivate) {
        if (ctx === kConsumePrivate || ctx === kCreatePublic)
          throw new ERR_CRYPTO_INVALID_KEY_OBJECT_TYPE(keyObjectTypeToString(type), 'private');
        if (type !== kKeyTypePublic) {
          throw new ERR_CRYPTO_INVALID_KEY_OBJECT_TYPE(keyObjectTypeToString(type),
                                                       'private or public');
        }
      }
    }

    const kKeyTypesBufferOnly = [
      'ArrayBuffer',
      'Buffer',
      'TypedArray',
      'DataView',
    ];

    function getKeyTypes({ allowKeyObject, allowURL = false }) {
      return [
        ...kKeyTypesBufferOnly,
        'string',
        ...(allowKeyObject ? ['KeyObject', 'CryptoKey'] : []),
        ...(allowURL ? ['URL'] : []),
      ];
    }

    function prepareStorePrivateKey(url, name, passphrase, encoding, properties) {

      let uri = getURLHref(url);
      if (StringPrototypeStartsWith(uri, 'file:'))
        uri = fileURLToPath(uri);

      validateString(uri, name);

      if (StringPrototypeIncludes(uri, '\u0000')) {
        throw new ERR_INVALID_ARG_VALUE(
          name, url, 'must be a URL without null bytes');
      }

      if (passphrase !== undefined) {
        if (!isStringOrBuffer(passphrase)) {
          throw new ERR_INVALID_ARG_VALUE(option('passphrase', name), passphrase);
        }
        if (typeof passphrase === 'string') {
          passphrase = encodeKeyString(passphrase, encoding);
        }
      }

      if (properties !== undefined) {
        validateString(properties, option('properties', name));

        if (StringPrototypeIncludes(properties, '\u0000')) {
          throw new ERR_INVALID_ARG_VALUE(
            option('properties', name),
            properties,
            'must be a string without null bytes');
        }
      }

      return {
        data: {
          uri,
          properties: properties ?? null,
        },
        format: kKeyFormatStore,
        passphrase: passphrase ?? null,
      };
    }

    function prepareAsymmetricKey(key, ctx, name = 'key') {
      if (typeof key === 'string') {
        return { format: kKeyFormatPEM, data: encodeKeyString(key) };
      }
      if (isArrayBufferView(key)) {
        return { format: kKeyFormatPEM, data: key };
      }
      const isPrivateKeyInput = ctx === kConsumePrivate || ctx === kCreatePrivate;

      if (isKeyObject(key)) {

        const slots = getKeyObjectSlots(key);
        validateAsymmetricKeyType(slots[kKeyObjectSlotType], ctx, key);
        return { data: slots[kKeyObjectSlotHandle] };
      }
      if (isCryptoKey(key)) {
        emitDEP0203();
        const slots = getSlots(key);
        validateAsymmetricKeyType(slots[kSlotType], ctx, key);
        return { data: slots[kSlotHandle] };
      }
      if (isPrivateKeyInput && isURLInstance(key)) {

        return prepareStorePrivateKey(key, name);
      }
      if (isAnyArrayBuffer(key)) {
        return { format: kKeyFormatPEM, data: key };
      }
      if (typeof key === 'object') {
        return prepareAsymmetricKeyOptions(key, ctx, name, isPrivateKeyInput);
      }

      throw new ERR_INVALID_ARG_TYPE(
        name,
        getKeyTypes({
          allowKeyObject: ctx !== kCreatePrivate,
          allowURL: isPrivateKeyInput,
        }),
        key);
    }

    function prepareAsymmetricKeyOptions(key, ctx, name, isPrivateKeyInput) {
      const { key: data, encoding, format, properties } = key;
      let isData = typeof data === 'string' || isArrayBufferView(data);

      if (!isData && isKeyObject(data)) {
        const slots = getKeyObjectSlots(data);
        validateAsymmetricKeyType(slots[kKeyObjectSlotType], ctx, data);
        return { data: slots[kKeyObjectSlotHandle] };
      }
      if (!isData && isCryptoKey(data)) {
        emitDEP0203();
        const slots = getSlots(data);
        validateAsymmetricKeyType(slots[kSlotType], ctx, data);
        return { data: slots[kSlotHandle] };
      }
      isData ||= isAnyArrayBuffer(data);
      if (!isData && isPrivateKeyInput && isURLInstance(data)) {

        return prepareStorePrivateKey(
          data,
          name,
          key.passphrase,
          encoding,
          properties);
      }
      if (format === 'jwk') {
        validateObject(data, `${name}.key`);
        return { data, format: kKeyFormatJWK };
      }
      if (format === 'raw-public' || format === 'raw-private' ||
                   format === 'raw-seed') {
        if (isPrivateKeyInput && format === 'raw-public') {
          throw new ERR_INVALID_ARG_VALUE(`${name}.format`, format);
        }
        if (!isData || typeof data === 'string') {
          throw new ERR_INVALID_ARG_TYPE(
            `${name}.key`,
            ['ArrayBuffer', 'Buffer', 'TypedArray', 'DataView'],
            data);
        }
        validateString(key.asymmetricKeyType, `${name}.asymmetricKeyType`);
        if (key.asymmetricKeyType === 'ec') {
          validateString(key.namedCurve, `${name}.namedCurve`);
        }
        const rawFormat = format === 'raw-public' ? kKeyFormatRawPublic :
          format === 'raw-private' ? kKeyFormatRawPrivate : kKeyFormatRawSeed;
        return {
          data,
          format: rawFormat,
          type: key.asymmetricKeyType,
          namedCurve: key.namedCurve ?? null,
        };
      }

      if (!isData) {
        throw new ERR_INVALID_ARG_TYPE(
          `${name}.key`,
          getKeyTypes({
            allowKeyObject: ctx !== kCreatePrivate,
            allowURL: isPrivateKeyInput,
          }),
          data);
      }

      const isPublic = isPrivateKeyInput ? false : undefined;
      const keyData = typeof data === 'string' ?
        encodeKeyString(data, encoding) : data;
      const parsed = parseKeyEncoding(key, undefined, isPublic, name);
      return {
        data: keyData,
        format: parsed.format,
        type: parsed.type,
        cipher: parsed.cipher,
        passphrase: parsed.passphrase,
      };
    }

    function preparePrivateKey(key, name) {
      return prepareAsymmetricKey(key, kConsumePrivate, name);
    }

    function preparePublicOrPrivateKey(key, name) {
      return prepareAsymmetricKey(key, kConsumePublic, name);
    }

    function prepareSecretKey(key, encoding, bufferOnly = false) {
      if (!bufferOnly) {
        if (isKeyObject(key)) {
          const type = getKeyObjectType(key);
          if (type !== 'secret')
            throw new ERR_CRYPTO_INVALID_KEY_OBJECT_TYPE(type, 'secret');
          return getKeyObjectHandle(key);
        }
        if (isCryptoKey(key)) {
          emitDEP0203();
          const type = getCryptoKeyType(key);
          if (type !== 'secret')
            throw new ERR_CRYPTO_INVALID_KEY_OBJECT_TYPE(type, 'secret');
          return getCryptoKeyHandle(key);
        }
      }
      if (typeof key !== 'string' &&
          !isArrayBufferView(key) &&
          !isAnyArrayBuffer(key)) {
        throw new ERR_INVALID_ARG_TYPE(
          'key',
          bufferOnly ? kKeyTypesBufferOnly : getKeyTypes({ allowKeyObject: true }),
          key);
      }
      return getArrayBufferOrView(key, 'key', encoding);
    }

    function createSecretKey(key, encoding) {
      key = prepareSecretKey(key, encoding, true);
      const handle = new KeyObjectHandle();
      handle.init(kKeyTypeSecret, key);
      return new SecretKeyObject(handle);
    }

    function createPublicKey(key) {
      const { format, type, data, passphrase, namedCurve } =
        prepareAsymmetricKey(key, kCreatePublic);
      const handle = new KeyObjectHandle();
      handle.init(kKeyTypePublic, data, format ?? null,
                  type ?? null, passphrase ?? null, namedCurve ?? null);
      return new PublicKeyObject(handle);
    }

    function parsePKCS12(bundle, options = kEmptyObject) {
      if (!isArrayBufferView(bundle) && !isAnyArrayBuffer(bundle)) {
        throw new ERR_INVALID_ARG_TYPE(
          'bundle',
          ['ArrayBuffer', 'TypedArray', 'DataView', 'Buffer'],
          bundle);
      }

      validateObject(options, 'options');
      const { passphrase } = options;

      let passBuf;
      if (passphrase !== undefined) {
        passBuf = getArrayBufferOrView(passphrase, 'options.passphrase', 'utf8');

        if (TypedArrayPrototypeIncludes(getBufferSourceBytes(passBuf), 0)) {
          throw new ERR_INVALID_ARG_VALUE(
            'options.passphrase', passphrase, 'must not contain null bytes');
        }

        if (isAnyArrayBuffer(passBuf)) passBuf = Buffer.from(passBuf);
      }

      const bundleBuf = isAnyArrayBuffer(bundle) ? Buffer.from(bundle) : bundle;

      const {
        0: keyHandle,
        1: certHandle,
        2: otherHandles,
      } = _parsePKCS12(bundleBuf, passBuf);

      const { InternalX509Certificate } = require('internal/crypto/x509');

      return {
        privateKey: keyHandle === null ? null : new PrivateKeyObject(keyHandle),
        certificate:
          certHandle === null ? null : new InternalX509Certificate(certHandle),
        additionalCertificates:
          ArrayPrototypeMap(otherHandles, (h) => new InternalX509Certificate(h)),
      };
    }

    function toCryptoKeySecret(
      keyData,
      algorithm,
      extractable,
      keyUsages,
    ) {
      let result;
      switch (algorithm.name) {
        case 'HMAC':

        case 'KMAC128':

        case 'KMAC256':
          result = require('internal/crypto/mac')
            .macImportKey('KeyObjectHandle', keyData, algorithm, extractable, keyUsages);
          break;
        case 'AES-CTR':

        case 'AES-CBC':

        case 'AES-GCM':

        case 'AES-KW':

        case 'AES-OCB':
          result = require('internal/crypto/aes')
            .aesImportKey(algorithm, 'KeyObjectHandle', keyData, extractable, keyUsages);
          break;
        case 'ChaCha20-Poly1305':
          result = require('internal/crypto/chacha20_poly1305')
            .c20pImportKey(algorithm, 'KeyObjectHandle', keyData, extractable, keyUsages);
          break;
        case 'HKDF':

        case 'PBKDF2':

        case 'Argon2d':

        case 'Argon2i':

        case 'Argon2id':
          result = importGenericSecretKey(
            algorithm,
            'KeyObjectHandle',
            keyData,
            extractable,
            keyUsages);
          break;
        default:
          throw lazyDOMException('Unrecognized algorithm name', 'NotSupportedError');
      }

      if (getCryptoKeyUsagesMask(result) === 0) {
        throw lazyDOMException(
          `Usages cannot be empty when importing a ${getCryptoKeyType(result)} key.`,
          'SyntaxError');
      }

      return result;
    }

    function toCryptoKey(
      keyData,
      algorithm,
      extractable,
      keyUsages,
    ) {
      let result;
      switch (algorithm.name) {
        case 'RSASSA-PKCS1-v1_5':

        case 'RSA-PSS':

        case 'RSA-OAEP':
          result = require('internal/crypto/rsa')
            .rsaImportKey('KeyObjectHandle', keyData, algorithm, extractable, keyUsages);
          break;
        case 'ECDSA':

        case 'ECDH':
          result = require('internal/crypto/ec')
            .ecImportKey('KeyObjectHandle', keyData, algorithm, extractable, keyUsages);
          break;
        case 'Ed25519':

        case 'Ed448':

        case 'X25519':

        case 'X448':
          result = require('internal/crypto/cfrg')
            .cfrgImportKey('KeyObjectHandle', keyData, algorithm, extractable, keyUsages);
          break;
        case 'ML-DSA-44':

        case 'ML-DSA-65':

        case 'ML-DSA-87':
          result = require('internal/crypto/ml_dsa')
            .mlDsaImportKey('KeyObjectHandle', keyData, algorithm, extractable, keyUsages);
          break;
        case 'ML-KEM-512':

        case 'ML-KEM-768':

        case 'ML-KEM-1024':
          result = require('internal/crypto/ml_kem')
            .mlKemImportKey('KeyObjectHandle', keyData, algorithm, extractable, keyUsages);
          break;
        default:
          throw lazyDOMException('Unrecognized algorithm name', 'NotSupportedError');
      }

      const resultType = getCryptoKeyType(result);
      if (resultType === 'private' && getCryptoKeyUsagesMask(result) === 0) {
        throw lazyDOMException(
          `Usages cannot be empty when importing a ${resultType} key.`,
          'SyntaxError');
      }

      return result;
    }

    function toPublicCryptoKey(key, keyUsages) {
      const handle = new KeyObjectHandle();
      handle.init(kKeyTypePublic, getCryptoKeyHandle(key),
                  null, null, null, null);
      return toCryptoKey(
        handle,
        getCryptoKeyAlgorithm(key),
        true,
        keyUsages);
    }

    function createPrivateKey(key) {
      const { format, type, data, passphrase, namedCurve } =
        prepareAsymmetricKey(key, kCreatePrivate);
      const handle = new KeyObjectHandle();
      handle.init(kKeyTypePrivate, data, format ?? null,
                  type ?? null, passphrase ?? null, namedCurve ?? null);
      return new PrivateKeyObject(handle);
    }

    function keyObjectTypeToString(type) {
      switch (type) {
        case kKeyTypeSecret: return 'secret';
        case kKeyTypePublic: return 'public';
        case kKeyTypePrivate: return 'private';
        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }
      }
    }

    function getKeyObjectType(key) {
      return keyObjectTypeToString(getKeyObjectTypeValue(key));
    }

    function getKeyObjectHandle(key) {
      return getKeyObjectSlots(key)[kKeyObjectSlotHandle];
    }

    function getKeyObjectSymmetricKeySize(key) {
      const slots = getKeyObjectSlots(key);
      if (slots[kKeyObjectSlotType] !== kKeyTypeSecret)
        throw new ERR_INVALID_THIS('SecretKeyObject');

      let cached = slots[kKeyObjectSlotSymmetricKeySize];
      if (cached === undefined) {
        cached = slots[kKeyObjectSlotHandle].getSymmetricKeySize();
        slots[kKeyObjectSlotSymmetricKeySize] = cached;
      }
      return cached;
    }

    function getKeyObjectAsymmetricKeyType(key) {
      const slots = getKeyObjectSlots(key);
      if (slots[kKeyObjectSlotType] === kKeyTypeSecret)
        throw new ERR_INVALID_THIS('AsymmetricKeyObject');

      let cached = slots[kKeyObjectSlotAsymmetricKeyType];
      if (cached === undefined) {
        cached = slots[kKeyObjectSlotHandle].getAsymmetricKeyType();
        slots[kKeyObjectSlotAsymmetricKeyType] = cached;
      }
      return cached;
    }

    function getKeyObjectAsymmetricKeyDetails(key) {
      const slots = getKeyObjectSlots(key);
      if (slots[kKeyObjectSlotType] === kKeyTypeSecret)
        throw new ERR_INVALID_THIS('AsymmetricKeyObject');

      let cached = slots[kKeyObjectSlotAsymmetricKeyDetails];
      if (cached === undefined) {
        let asymmetricKeyType = slots[kKeyObjectSlotAsymmetricKeyType];
        if (asymmetricKeyType === undefined) {
          asymmetricKeyType = slots[kKeyObjectSlotHandle].getAsymmetricKeyType();
          slots[kKeyObjectSlotAsymmetricKeyType] = asymmetricKeyType;
        }
        switch (asymmetricKeyType) {
          case 'rsa':
          case 'rsa-pss':
          case 'dsa':
          case 'ec':
            cached = normalizeKeyDetails(
              slots[kKeyObjectSlotHandle].keyDetail({ __proto__: null }),
            );
            break;
          default:
            cached = kEmptyObject;
            break;
        }
        slots[kKeyObjectSlotAsymmetricKeyDetails] = cached;
      }
      return cached;
    }

    let getSlots;
    let isCryptoKey;

    const kSlotType = 0;
    const kSlotExtractable = 1;
    const kSlotAlgorithm = 2;
    const kSlotUsagesMask = 3;
    const kSlotHandle = 4;
    const kSlotSecondaryHandle = 5;
    const kSlotSeedData = 6;
    const kSlotClonedAlgorithm = 7;
    const kSlotClonedUsages = 8;
    const kSlotUsages = 9;

    function cloneAlgorithm(raw) {
      const cloned = { ...raw };
      if (ObjectPrototypeHasOwnProperty(cloned, 'hash') &&
          cloned.hash !== undefined) {
        cloned.hash = { ...cloned.hash };
      }
      if (ObjectPrototypeHasOwnProperty(cloned, 'publicExponent') &&
          cloned.publicExponent !== undefined) {
        cloned.publicExponent = new Uint8Array(cloned.publicExponent);
      }
      return cloned;
    }

    function cloneInternalAlgorithm(raw) {
      const cloned = { __proto__: null, ...raw };
      if (ObjectPrototypeHasOwnProperty(cloned, 'hash') &&
          cloned.hash !== undefined) {
        cloned.hash = { __proto__: null, ...cloned.hash };
      }
      if (ObjectPrototypeHasOwnProperty(cloned, 'publicExponent') &&
          cloned.publicExponent !== undefined) {
        cloned.publicExponent = new Uint8Array(cloned.publicExponent);
      }
      return cloned;
    }

    const {
      0: CryptoKey,
      1: InternalCryptoKey,
    } = createCryptoKeyClass((NativeCryptoKey) => {
      class CryptoKey {
        constructor() {
          throw new ERR_ILLEGAL_CONSTRUCTOR();
        }

        [kInspect](depth, options) {
          if (depth < 0)
            return this;

          if (!isCryptoKey(this))
            throw new ERR_INVALID_THIS('CryptoKey');

          const opts = {
            ...options,
            depth: options.depth == null ? null : options.depth - 1,
          };

          return `CryptoKey ${inspect({
            type: getCryptoKeyType(this),
            extractable: getCryptoKeyExtractable(this),
            algorithm: cloneAlgorithm(getCryptoKeyAlgorithm(this)),
            usages: getUsagesFromMask(getCryptoKeyUsagesMask(this)),
          }, opts)}`;
        }

        get type() {
          if (!isCryptoKey(this))
            throw new ERR_INVALID_THIS('CryptoKey');
          return getCryptoKeyType(this);
        }

        get extractable() {
          if (!isCryptoKey(this))
            throw new ERR_INVALID_THIS('CryptoKey');
          return getCryptoKeyExtractable(this);
        }

        get algorithm() {
          if (!isCryptoKey(this))
            throw new ERR_INVALID_THIS('CryptoKey');
          const slots = getSlots(this);
          let cached = slots[kSlotClonedAlgorithm];
          if (cached === undefined) {
            cached = cloneAlgorithm(slots[kSlotAlgorithm]);
            slots[kSlotClonedAlgorithm] = cached;
          }
          return cached;
        }

        get usages() {
          if (!isCryptoKey(this))
            throw new ERR_INVALID_THIS('CryptoKey');
          const slots = getSlots(this);
          let cached = slots[kSlotClonedUsages];
          if (cached === undefined) {
            cached = getUsagesFromMask(slots[kSlotUsagesMask]);
            slots[kSlotClonedUsages] = cached;
          }
          return cached;
        }
      }

      class InternalCryptoKey extends NativeCryptoKey {
        #slots;

        constructor(
          handle,
          algorithm,
          usagesMask,
          extractable,
          secondaryHandle,
          seedData) {
          if (algorithm !== undefined)
            algorithm = cloneInternalAlgorithm(algorithm);
          if (seedData !== undefined)
            seedData = new Uint8Array(seedData);
          super(
            handle,
            algorithm,
            usagesMask,
            extractable,
            secondaryHandle,
            seedData);
          ObjectSetPrototypeOf(this, CryptoKey.prototype);
          if (algorithm !== undefined) {
            this.#slots = [
              handle.getKeyType(),
              extractable,
              algorithm,
              usagesMask,
              handle,
              secondaryHandle,
              seedData,
            ];
          }
        }

        static {
          isCryptoKey = (key) => {
            if (key == null || typeof key !== 'object') return false;
            return #slots in key || isNativeCryptoKey(key);
          };
          getSlots = (key) => {
            const cached = key.#slots;
            if (cached !== undefined) return cached;
            const slots = nativeGetCryptoKeySlots(key);
            slots[kSlotAlgorithm] = cloneInternalAlgorithm(slots[kSlotAlgorithm]);
            if (slots[kSlotSeedData] !== undefined)
              slots[kSlotSeedData] = new Uint8Array(slots[kSlotSeedData]);
            key.#slots = slots;
            return slots;
          };
        }
      }

      InternalCryptoKey.prototype.constructor = CryptoKey;
      ObjectSetPrototypeOf(InternalCryptoKey.prototype, CryptoKey.prototype);

      ObjectDefineProperties(CryptoKey.prototype, {
        type: kEnumerableProperty,
        extractable: kEnumerableProperty,
        algorithm: kEnumerableProperty,
        usages: kEnumerableProperty,
        [SymbolToStringTag]: {
          __proto__: null,
          configurable: true,
          value: 'CryptoKey',
        },
      });

      return [CryptoKey, InternalCryptoKey];
    });

    function getCryptoKeyType(key) {
      switch (getSlots(key)[kSlotType]) {
        case kKeyTypeSecret: return 'secret';
        case kKeyTypePublic: return 'public';
        case kKeyTypePrivate: return 'private';
        default: {
          const assert = require('internal/assert');
          assert.fail('Unreachable code');
        }
      }
    }

    function getCryptoKeyExtractable(key) {
      return getSlots(key)[kSlotExtractable];
    }

    function getCryptoKeyAlgorithm(key) {
      return getSlots(key)[kSlotAlgorithm];
    }

    function getCryptoKeyUsagesMask(key) {
      return getSlots(key)[kSlotUsagesMask];
    }

    function hasCryptoKeyUsage(key, usage) {
      return hasUsage(getCryptoKeyUsagesMask(key), usage);
    }

    function getCryptoKeyUsagesFromSlots(slots) {
      let usages = slots[kSlotUsages];
      if (usages === undefined) {
        usages = getUsagesFromMask(slots[kSlotUsagesMask]);
        slots[kSlotUsages] = usages;
      }
      return usages;
    }

    function getCryptoKeyUsages(key) {
      return getCryptoKeyUsagesFromSlots(getSlots(key));
    }

    function getCryptoKeyHandle(key) {
      return getSlots(key)[kSlotHandle];
    }

    function getCryptoKeySecondaryHandle(key) {
      return getSlots(key)[kSlotSecondaryHandle];
    }

    function getCryptoKeySeedData(key) {
      return getSlots(key)[kSlotSeedData];
    }

    function importGenericSecretKey(
      algorithm,
      format,
      keyData,
      extractable,
      keyUsages,
    ) {
      const usagesSet = toUsagesSet(keyUsages);
      const { name } = algorithm;
      if (extractable)
        throw lazyDOMException(`${name} keys are not extractable`, 'SyntaxError');

      if (hasAnyNotIn(usagesSet, ['deriveKey', 'deriveBits'])) {
        throw lazyDOMException(
          `Unsupported key usage for a ${name} key`,
          'SyntaxError');
      }

      let handle;
      switch (format) {
        case 'KeyObjectHandle': {
          handle = keyData;
          break;
        }
        case 'raw-secret':
        case 'raw': {
          handle = new KeyObjectHandle();
          handle.init(kKeyTypeSecret, keyData);
          break;
        }
        default:
          return undefined;
      }

      return new InternalCryptoKey(
        handle,
        { name },
        getUsagesMask(usagesSet),
        false);
    }

    module.exports = {

      createSecretKey,
      createPublicKey,
      createPrivateKey,
      parsePKCS12,
      KeyObject,
      CryptoKey,
      InternalCryptoKey,

      parsePublicKeyEncoding,
      parsePrivateKeyEncoding,
      parseKeyEncoding,
      toPublicCryptoKey,
      prepareAsymmetricKey,
      kConsumePublic,
      kConsumePrivate,
      kCreatePublic,
      kCreatePrivate,
      preparePrivateKey,
      preparePublicOrPrivateKey,
      prepareSecretKey,
      SecretKeyObject,
      PublicKeyObject,
      PrivateKeyObject,
      isKeyObject,
      getKeyObjectType,
      getKeyObjectHandle,
      getKeyObjectSymmetricKeySize,
      getKeyObjectAsymmetricKeyType,
      getKeyObjectAsymmetricKeyDetails,
      isCryptoKey,
      getCryptoKeyType,
      getCryptoKeyExtractable,
      getCryptoKeyAlgorithm,
      getCryptoKeyUsages,
      getCryptoKeyUsagesMask,
      hasCryptoKeyUsage,
      getCryptoKeyHandle,
      getCryptoKeySecondaryHandle,
      getCryptoKeySeedData,
      importGenericSecretKey,
    };
  },

  "internal/crypto/pbkdf2": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayBuffer,
      FunctionPrototypeCall,
      PromiseResolve,
    } = primordials;

    const { Buffer } = require('buffer');

    const {
      PBKDF2Job,
      kCryptoJobAsync,
      kCryptoJobSync,
      kCryptoJobWebCrypto,
    } = internalBinding('crypto');

    const {
      isInt32,
      validateFunction,
      validateInt32,
      validateString,
    } = require('internal/validators');

    const {
      getArrayBufferOrView,
      normalizeHashName,
      jobPromise,
    } = require('internal/crypto/util');

    const {
      lazyDOMException,
    } = require('internal/util');

    const {
      getCryptoKeyHandle,
    } = require('internal/crypto/keys');

    function pbkdf2(password, salt, iterations, keylen, digest, callback) {
      if (typeof digest === 'function') {
        callback = digest;
        digest = undefined;
      }

      ({ password, salt, iterations, keylen, digest } =
        check(password, salt, iterations, keylen, digest));

      validateFunction(callback, 'callback');

      const job = new PBKDF2Job(
        kCryptoJobAsync,
        password,
        salt,
        iterations,
        keylen,
        digest);

      job.ondone = (err, result) => {
        if (err !== undefined)
          return FunctionPrototypeCall(callback, job, err);
        const buf = Buffer.from(result);
        return FunctionPrototypeCall(callback, job, null, buf);
      };

      job.run();
    }

    function pbkdf2Sync(password, salt, iterations, keylen, digest) {
      ({ password, salt, iterations, keylen, digest } =
        check(password, salt, iterations, keylen, digest));

      const job = new PBKDF2Job(
        kCryptoJobSync,
        password,
        salt,
        iterations,
        keylen,
        digest);

      const { 0: err, 1: result } = job.run();
      if (err !== undefined)
        throw err;

      return Buffer.from(result);
    }

    function check(password, salt, iterations, keylen, digest) {
      validateString(digest, 'digest');

      password = getArrayBufferOrView(password, 'password');
      salt = getArrayBufferOrView(salt, 'salt');

      validateInt32(iterations, 'iterations', 1);
      validateInt32(keylen, 'keylen', 0);

      keylen += 0;

      return { password, salt, iterations, keylen, digest };
    }

    function validatePbkdf2DeriveBits({ iterations }, length) {
      if (length === null)
        throw lazyDOMException('length cannot be null', 'OperationError');

      if (length % 8) {
        throw lazyDOMException(
          'length must be a multiple of 8',
          'OperationError');
      }
      if (iterations === 0)
        throw lazyDOMException('iterations cannot be zero', 'OperationError');
      if (length !== 0 && !isInt32(iterations)) {
        throw lazyDOMException(
          'iterations exceeds the implementation limit', 'OperationError');
      }
    }

    function pbkdf2DeriveBits(algorithm, baseKey, length) {
      validatePbkdf2DeriveBits(algorithm, length);
      const { iterations, hash, salt } = algorithm;

      if (length === 0)
        return PromiseResolve(new ArrayBuffer(0));

      return jobPromise(() => new PBKDF2Job(
        kCryptoJobWebCrypto,
        getCryptoKeyHandle(baseKey),
        salt,
        iterations,
        length / 8,
        normalizeHashName(hash.name)));
    }

    module.exports = {
      pbkdf2,
      pbkdf2Sync,
      pbkdf2DeriveBits,
      validatePbkdf2DeriveBits,
    };
  },

  "internal/crypto/provider_mac": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeCall,
      ObjectSetPrototypeOf,
      StringPrototypeIncludes,
      StringPrototypeToLowerCase,
      Symbol,
    } = primordials;

    const {
      Mac: _Mac,
    } = internalBinding('crypto');

    const {
      getCachedMacId,
      getMacCache,
      kHandle,
    } = require('internal/crypto/util');

    const {
      getKeyObjectHandle,
      getKeyObjectType,
      isKeyObject,
    } = require('internal/crypto/keys');

    const {
      normalizeEncoding,
    } = require('internal/util');

    const {
      codes: {
        ERR_CRYPTO_MAC_FINALIZED,
        ERR_CRYPTO_MAC_UPDATE_FAILED,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
      },
    } = require('internal/errors');

    const {
      validateEncoding,
      validateObject,
      validateString,
      validateUint32,
    } = require('internal/validators');

    const {
      isAnyArrayBuffer,
      isArrayBufferView,
    } = require('internal/util/types');

    const LazyTransform = require('internal/streams/lazy_transform');

    const kState = Symbol('kState');
    const kFinalized = Symbol('kFinalized');

    function validateName(value, name) {
      validateString(value, name);
      if (value.length === 0 || StringPrototypeIncludes(value, '\0')) {
        throw new ERR_INVALID_ARG_VALUE(
          name, value, 'must be non-empty and contain no NUL bytes');
      }
      return value;
    }

    function normalizeBytes(value, name) {
      if (!isArrayBufferView(value) && !isAnyArrayBuffer(value)) {
        throw new ERR_INVALID_ARG_TYPE(
          name, ['ArrayBuffer', 'Buffer', 'TypedArray', 'DataView'], value);
      }
      return value;
    }

    function createHandle(algorithm, key, options) {
      const name = validateName(algorithm, 'algorithm');
      let digest;
      let cipher;
      let iv;
      let customization;
      let salt;
      let outputLength;
      let hasExtendedOptions = false;

      if (options !== undefined) {
        validateObject(options, 'options');

        const digestOption = options.digest;
        if (digestOption !== undefined) {
          digest = validateName(digestOption, 'options.digest');
        }
        const cipherOption = options.cipher;
        if (cipherOption !== undefined) {
          cipher = validateName(cipherOption, 'options.cipher');
          hasExtendedOptions = true;
        }
        const ivOption = options.iv;
        if (ivOption !== undefined) {
          iv = normalizeBytes(ivOption, 'options.iv');
          hasExtendedOptions = true;
        }
        const customizationOption = options.customization;
        if (customizationOption !== undefined) {
          customization = normalizeBytes(
            customizationOption, 'options.customization');
          hasExtendedOptions = true;
        }
        const saltOption = options.salt;
        if (saltOption !== undefined) {
          salt = normalizeBytes(saltOption, 'options.salt');
          hasExtendedOptions = true;
        }
        const outputLengthOption = options.outputLength;
        if (outputLengthOption !== undefined) {
          outputLength = outputLengthOption;
          validateUint32(outputLength, 'options.outputLength');
          outputLength += 0;
          hasExtendedOptions = true;
        }
      }

      key = normalizeKey(key);
      const id = getCachedMacId(name);
      const cache = getMacCache();
      if (!hasExtendedOptions) {
        return new _Mac(name, id, cache, key, digest);
      }
      return new _Mac(
        name,
        id,
        cache,
        key,
        digest,
        cipher,
        iv,
        customization,
        salt,
        outputLength,
      );
    }

    function normalizeKey(key) {
      if (isKeyObject(key)) {
        if (getKeyObjectType(key) !== 'secret') {
          throw new ERR_INVALID_ARG_TYPE(
            'key', ['ArrayBuffer', 'Buffer', 'TypedArray', 'DataView', 'KeyObject'], key);
        }
        return getKeyObjectHandle(key);
      }
      if (!isArrayBufferView(key) && !isAnyArrayBuffer(key)) {
        throw new ERR_INVALID_ARG_TYPE(
          'key', ['ArrayBuffer', 'Buffer', 'TypedArray', 'DataView', 'KeyObject'], key);
      }
      return key;
    }

    function normalizeOutputEncoding(outputEncoding) {
      if (outputEncoding === undefined) return 'buffer';
      validateString(outputEncoding, 'outputEncoding');
      if (StringPrototypeToLowerCase(outputEncoding) === 'buffer') return 'buffer';
      const normalized = normalizeEncoding(outputEncoding);
      if (normalized === undefined) {
        throw new ERR_INVALID_ARG_VALUE('outputEncoding', outputEncoding);
      }
      return normalized;
    }

    function normalizeInputEncoding(data, inputEncoding) {
      if (inputEncoding === undefined) return undefined;
      validateString(inputEncoding, 'inputEncoding');
      const normalized = normalizeEncoding(inputEncoding);
      if (normalized === undefined) {
        throw new ERR_INVALID_ARG_VALUE('inputEncoding', inputEncoding);
      }
      validateEncoding(data, normalized);
      return normalized;
    }

    function updateHandle(mac, data, encoding) {
      const state = mac[kState];
      let updated;
      try {
        updated = mac[kHandle].update(data, encoding);
      } catch (error) {
        state[kFinalized] = true;
        throw error;
      }
      if (!updated) {
        state[kFinalized] = true;
        throw new ERR_CRYPTO_MAC_UPDATE_FAILED();
      }
    }

    function finalizeHandle(mac, outputEncoding) {
      const state = mac[kState];
      state[kFinalized] = true;
      return mac[kHandle].final(outputEncoding);
    }

    function Mac(algorithm, key, options) {
      if (!new.target) return new Mac(algorithm, key, options);
      this[kHandle] = createHandle(algorithm, key, options);
      this[kState] = {
        [kFinalized]: false,
      };
      FunctionPrototypeCall(LazyTransform, this, options);
    }

    ObjectSetPrototypeOf(Mac.prototype, LazyTransform.prototype);
    ObjectSetPrototypeOf(Mac, LazyTransform);

    Mac.prototype._transform = function _transform(chunk, encoding, callback) {
      if (this[kState][kFinalized]) {
        callback(new ERR_CRYPTO_MAC_FINALIZED());
        return;
      }
      try {
        updateHandle(this, chunk, encoding);
      } catch (error) {
        callback(error);
        return;
      }
      callback();
    };

    Mac.prototype._flush = function _flush(callback) {
      if (this[kState][kFinalized]) {
        callback(new ERR_CRYPTO_MAC_FINALIZED());
        return;
      }
      try {
        const result = finalizeHandle(this);
        if (result.length !== 0) this.push(result);
      } catch (error) {
        callback(error);
        return;
      }
      callback();
    };

    Mac.prototype.update = function update(data, encoding) {
      if (this[kState][kFinalized]) throw new ERR_CRYPTO_MAC_FINALIZED();
      if (typeof data === 'string') {
        encoding = normalizeInputEncoding(data, encoding);
      } else if (!isArrayBufferView(data)) {
        throw new ERR_INVALID_ARG_TYPE(
          'data', ['string', 'Buffer', 'TypedArray', 'DataView'], data);
      }
      updateHandle(this, data, encoding);
      return this;
    };

    Mac.prototype.final = function final(outputEncoding) {
      if (this[kState][kFinalized]) throw new ERR_CRYPTO_MAC_FINALIZED();
      if (outputEncoding === undefined) return finalizeHandle(this);
      outputEncoding = normalizeOutputEncoding(outputEncoding);
      if (outputEncoding === 'buffer') return finalizeHandle(this);
      return finalizeHandle(this, outputEncoding);
    };

    module.exports = {
      Mac,
    };
  },

  "internal/crypto/random": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Array,
      ArrayBufferPrototypeGetByteLength,
      ArrayPrototypeForEach,
      ArrayPrototypePush,
      ArrayPrototypeShift,
      ArrayPrototypeSplice,
      BigInt,
      BigIntPrototypeToString,
      DataView,
      DataViewPrototypeGetByteLength,
      DataViewPrototypeGetUint8,
      DateNow,
      FunctionPrototypeBind,
      FunctionPrototypeCall,
      MathMin,
      NumberIsNaN,
      NumberIsSafeInteger,
      NumberPrototypeToString,
      StringFromCharCodeApply,
      StringPrototypePadStart,
      TypedArrayPrototypeGetBuffer,
      TypedArrayPrototypeGetByteLength,
      TypedArrayPrototypeGetLength,
      TypedArrayPrototypeGetSymbolToStringTag,
      Uint8Array,
    } = primordials;

    const {
      RandomBytesJob,
      RandomPrimeJob,
      CheckPrimeJob,
      kCryptoJobAsync,
      kCryptoJobSync,
      randomFillSync: randomFillSyncImpl,
      secureBuffer,
    } = internalBinding('crypto');

    const {
      kEmptyObject,
      lazyDOMException,
    } = require('internal/util');

    const { Buffer, kMaxLength } = require('buffer');

    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
        ERR_OPERATION_FAILED,
        ERR_OUT_OF_RANGE,
      },
    } = require('internal/errors');

    const {
      validateNumber,
      validateBoolean,
      validateFunction,
      validateInt32,
      validateObject,
    } = require('internal/validators');

    const {
      isArrayBufferView,
      isAnyArrayBuffer,
      isDataView,
      isSharedArrayBuffer,
      isTypedArray,
      isFloat16Array,
      isFloat32Array,
      isFloat64Array,
    } = require('internal/util/types');

    const { FastBuffer } = require('internal/buffer');

    const kMaxInt32 = 2 ** 31 - 1;
    const kMaxPossibleLength = MathMin(kMaxLength, kMaxInt32);

    function getByteLength(buf) {
      if (isArrayBufferView(buf)) {
        return isDataView(buf) ?
          DataViewPrototypeGetByteLength(buf) : TypedArrayPrototypeGetByteLength(buf);
      }
      if (isSharedArrayBuffer(buf))
        return TypedArrayPrototypeGetByteLength(new Uint8Array(buf));
      return ArrayBufferPrototypeGetByteLength(buf);
    }

    function getElementSize(buf) {
      switch (TypedArrayPrototypeGetSymbolToStringTag(buf)) {
        case 'Int16Array':
        case 'Uint16Array':
        case 'Float16Array':
          return 2;
        case 'Int32Array':
        case 'Uint32Array':
        case 'Float32Array':
          return 4;
        case 'Float64Array':
        case 'BigInt64Array':
        case 'BigUint64Array':
          return 8;
        default:
          return 1;
      }
    }

    function assertOffset(offset, elementSize, length) {
      validateNumber(offset, 'offset');
      offset *= elementSize;

      const maxLength = MathMin(length, kMaxPossibleLength);
      if (NumberIsNaN(offset) || offset > maxLength || offset < 0) {
        throw new ERR_OUT_OF_RANGE('offset', `>= 0 && <= ${maxLength}`, offset);
      }

      return offset >>> 0;
    }

    function assertSize(size, elementSize, offset, length) {
      validateNumber(size, 'size');
      size *= elementSize;

      if (NumberIsNaN(size) || size > kMaxPossibleLength || size < 0) {
        throw new ERR_OUT_OF_RANGE('size',
                                   `>= 0 && <= ${kMaxPossibleLength}`, size);
      }

      if (size + offset > length) {
        throw new ERR_OUT_OF_RANGE('size + offset', `<= ${length}`, size + offset);
      }

      return size >>> 0;
    }

    function randomBytes(size, callback) {
      size = assertSize(size, 1, 0, Infinity);
      if (callback !== undefined) {
        validateFunction(callback, 'callback');
      }

      const buf = new FastBuffer(size);

      if (callback === undefined) {
        randomFillSync(TypedArrayPrototypeGetBuffer(buf), 0, size);
        return buf;
      }

      randomFill(TypedArrayPrototypeGetBuffer(buf), 0, size, function(error) {
        if (error) return FunctionPrototypeCall(callback, this, error);
        FunctionPrototypeCall(callback, this, null, buf);
      });
    }

    function randomFillSync(buf, offset = 0, size) {
      if (!isAnyArrayBuffer(buf) && !isArrayBufferView(buf)) {
        throw new ERR_INVALID_ARG_TYPE(
          'buf',
          ['ArrayBuffer', 'ArrayBufferView'],
          buf);
      }

      const elementSize = getElementSize(buf);
      const byteLength = getByteLength(buf);

      offset = assertOffset(offset, elementSize, byteLength);

      if (size === undefined) {
        size = byteLength - offset;
      } else {
        size = assertSize(size, elementSize, offset, byteLength);
      }

      if (size === 0)
        return buf;

      randomFillSyncImpl(buf, offset, size);
      return buf;
    }

    function randomFill(buf, offset, size, callback) {
      if (!isAnyArrayBuffer(buf) && !isArrayBufferView(buf)) {
        throw new ERR_INVALID_ARG_TYPE(
          'buf',
          ['ArrayBuffer', 'ArrayBufferView'],
          buf);
      }

      const elementSize = getElementSize(buf);

      if (typeof offset === 'function') {
        callback = offset;
        offset = 0;

        size = isTypedArray(buf) ? TypedArrayPrototypeGetLength(buf) : undefined;
      } else if (typeof size === 'function') {
        callback = size;
        size = (isTypedArray(buf) ? TypedArrayPrototypeGetLength(buf) : getByteLength(buf)) - offset;
      } else {
        validateFunction(callback, 'callback');
      }

      const byteLength = getByteLength(buf);
      offset = assertOffset(offset, elementSize, byteLength);

      if (size === undefined) {
        size = byteLength - offset;
      } else {
        size = assertSize(size, elementSize, offset, byteLength);
      }

      if (size === 0) {
        callback(null, buf);
        return;
      }

      const job = new RandomBytesJob(
        kCryptoJobAsync,
        buf,
        offset,
        size);
      job.ondone = FunctionPrototypeBind(onJobDone, job, buf, callback);
      job.run();
    }

    const RAND_MAX = 0xFFFF_FFFF_FFFF;

    const randomCache = new FastBuffer(6 * 1024);
    let randomCacheOffset = randomCache.length;
    let asyncCacheFillInProgress = false;
    const asyncCachePendingTasks = [];

    function randomInt(min, max, callback) {

      const minNotSpecified = typeof max === 'undefined' ||
        typeof max === 'function';

      if (minNotSpecified) {
        callback = max;
        max = min;
        min = 0;
      }

      const isSync = typeof callback === 'undefined';
      if (!isSync) {
        validateFunction(callback, 'callback');
      }
      if (!NumberIsSafeInteger(min)) {
        throw new ERR_INVALID_ARG_TYPE('min', 'a safe integer', min);
      }
      if (!NumberIsSafeInteger(max)) {
        throw new ERR_INVALID_ARG_TYPE('max', 'a safe integer', max);
      }
      if (max <= min) {
        throw new ERR_OUT_OF_RANGE(
          'max', `greater than the value of "min" (${min})`, max,
        );
      }

      const range = max - min;

      if (!(range <= RAND_MAX)) {
        throw new ERR_OUT_OF_RANGE(`max${minNotSpecified ? '' : ' - min'}`,
                                   `<= ${RAND_MAX}`, range);
      }

      const randLimit = RAND_MAX - (RAND_MAX % range);

      while (isSync || (randomCacheOffset < randomCache.length)) {
        if (randomCacheOffset === randomCache.length) {

          randomFillSync(randomCache);
          randomCacheOffset = 0;
        }

        const x = randomCache.readUIntBE(randomCacheOffset, 6);
        randomCacheOffset += 6;

        if (x < randLimit) {
          const n = (x % range) + min;
          if (isSync) return n;
          process.nextTick(callback, undefined, n);
          return;
        }
      }

      ArrayPrototypePush(asyncCachePendingTasks, { min, max, callback });
      asyncRefillRandomIntCache();
    }

    function asyncRefillRandomIntCache() {
      if (asyncCacheFillInProgress)
        return;

      asyncCacheFillInProgress = true;
      randomFill(randomCache, (err) => {
        asyncCacheFillInProgress = false;

        const tasks = asyncCachePendingTasks;
        const errorReceiver = err && ArrayPrototypeShift(tasks);
        if (!err)
          randomCacheOffset = 0;

        ArrayPrototypeForEach(ArrayPrototypeSplice(tasks, 0), (task) => {
          randomInt(task.min, task.max, task.callback);
        });

        if (errorReceiver)
          errorReceiver.callback(err);
      });
    }

    function onJobDone(buf, callback, error) {
      if (error) return FunctionPrototypeCall(callback, this, error);
      FunctionPrototypeCall(callback, this, null, buf);
    }

    function getRandomValues(data) {
      if (!isTypedArray(data) ||
          isFloat16Array(data) ||
          isFloat32Array(data) ||
          isFloat64Array(data)) {

        throw lazyDOMException(
          'The data argument must be an integer-type TypedArray',
          'TypeMismatchError');
      }
      const byteLength = TypedArrayPrototypeGetByteLength(data);
      if (byteLength > 65536) {
        const { QuotaExceededError } = internalBinding('messaging');
        throw new QuotaExceededError(
          'The requested length exceeds 65,536 bytes');
      }
      randomFillSync(data, 0);
      return data;
    }

    const kBatchSize = 128;
    let uuidData;
    let uuidNotBuffered;
    let uuidBatch = 0;

    let hexBytesCache;
    function getHexBytes() {
      if (hexBytesCache === undefined) {
        hexBytesCache = new Array(256);
        for (let i = 0; i < hexBytesCache.length; i++) {
          const hex = NumberPrototypeToString(i, 16);
          hexBytesCache[i] = StringPrototypePadStart(hex, 2, '0');
        }
      }
      return hexBytesCache;
    }

    function serializeUUID(buf, version, variant, offset = 0) {
      const kHexBytes = getHexBytes();

      return kHexBytes[buf[offset]] +
        kHexBytes[buf[offset + 1]] +
        kHexBytes[buf[offset + 2]] +
        kHexBytes[buf[offset + 3]] +
        '-' +
        kHexBytes[buf[offset + 4]] +
        kHexBytes[buf[offset + 5]] +
        '-' +
        kHexBytes[(buf[offset + 6] & 0x0f) | version] +
        kHexBytes[buf[offset + 7]] +
        '-' +
        kHexBytes[(buf[offset + 8] & 0x3f) | variant] +
        kHexBytes[buf[offset + 9]] +
        '-' +
        kHexBytes[buf[offset + 10]] +
        kHexBytes[buf[offset + 11]] +
        kHexBytes[buf[offset + 12]] +
        kHexBytes[buf[offset + 13]] +
        kHexBytes[buf[offset + 14]] +
        kHexBytes[buf[offset + 15]];
    }

    function getBufferedUUID() {
      uuidData ??= secureBuffer(16 * kBatchSize);
      if (uuidData === undefined)
        throw new ERR_OPERATION_FAILED('Out of memory');

      if (uuidBatch === 0) randomFillSync(uuidData);
      uuidBatch = (uuidBatch + 1) % kBatchSize;
      return serializeUUID(uuidData, 0x40, 0x80, uuidBatch * 16);
    }

    function getUnbufferedUUID() {
      uuidNotBuffered ??= secureBuffer(16);
      if (uuidNotBuffered === undefined)
        throw new ERR_OPERATION_FAILED('Out of memory');
      randomFillSync(uuidNotBuffered);
      return serializeUUID(uuidNotBuffered, 0x40, 0x80);
    }

    function randomUUID(options) {
      if (options !== undefined)
        validateObject(options, 'options');
      const {
        disableEntropyCache = false,
      } = options || kEmptyObject;

      validateBoolean(disableEntropyCache, 'options.disableEntropyCache');

      return disableEntropyCache ? getUnbufferedUUID() : getBufferedUUID();
    }

    function writeTimestamp(buf, offset) {
      const now = DateNow();
      const msb = now / (2 ** 32);
      buf[offset] = msb >>> 8;
      buf[offset + 1] = msb;
      buf[offset + 2] = now >>> 24;
      buf[offset + 3] = now >>> 16;
      buf[offset + 4] = now >>> 8;
      buf[offset + 5] = now;
    }

    function getBufferedUUIDv7() {
      uuidData ??= secureBuffer(16 * kBatchSize);
      if (uuidData === undefined)
        throw new ERR_OPERATION_FAILED('Out of memory');

      if (uuidBatch === 0) randomFillSync(uuidData);
      uuidBatch = (uuidBatch + 1) % kBatchSize;
      const offset = uuidBatch * 16;
      writeTimestamp(uuidData, offset);
      return serializeUUID(uuidData, 0x70, 0x80, offset);
    }

    function getUnbufferedUUIDv7() {
      uuidNotBuffered ??= secureBuffer(16);
      if (uuidNotBuffered === undefined)
        throw new ERR_OPERATION_FAILED('Out of memory');
      randomFillSync(uuidNotBuffered, 6);
      writeTimestamp(uuidNotBuffered, 0);
      return serializeUUID(uuidNotBuffered, 0x70, 0x80);
    }

    function randomUUIDv7(options) {
      if (options !== undefined)
        validateObject(options, 'options');
      const {
        disableEntropyCache = false,
      } = options || kEmptyObject;

      validateBoolean(disableEntropyCache, 'options.disableEntropyCache');

      return disableEntropyCache ? getUnbufferedUUIDv7() : getBufferedUUIDv7();
    }

    function createRandomPrimeJob(type, size, options) {
      validateObject(options, 'options');

      const {
        safe = false,
        bigint = false,
      } = options;
      let {
        add,
        rem,
      } = options;

      validateBoolean(safe, 'options.safe');
      validateBoolean(bigint, 'options.bigint');

      if (add !== undefined) {
        if (typeof add === 'bigint') {
          add = unsignedBigIntToBuffer(add, 'options.add');
        } else if (!isAnyArrayBuffer(add) && !isArrayBufferView(add)) {
          throw new ERR_INVALID_ARG_TYPE(
            'options.add',
            [
              'ArrayBuffer',
              'TypedArray',
              'Buffer',
              'DataView',
              'bigint',
            ],
            add);
        }
      }

      if (rem !== undefined) {
        if (typeof rem === 'bigint') {
          rem = unsignedBigIntToBuffer(rem, 'options.rem');
        } else if (!isAnyArrayBuffer(rem) && !isArrayBufferView(rem)) {
          throw new ERR_INVALID_ARG_TYPE(
            'options.rem',
            [
              'ArrayBuffer',
              'TypedArray',
              'Buffer',
              'DataView',
              'bigint',
            ],
            rem);
        }
      }

      const job = new RandomPrimeJob(type, size, safe, add, rem);
      job.result = bigint ? arrayBufferToUnsignedBigInt : (p) => p;
      return job;
    }

    function generatePrime(size, options, callback) {
      validateInt32(size, 'size', 1);
      if (typeof options === 'function') {
        callback = options;
        options = kEmptyObject;
      }
      validateFunction(callback, 'callback');

      const job = createRandomPrimeJob(kCryptoJobAsync, size, options);
      job.ondone = (err, prime) => {
        if (err) {
          callback(err);
          return;
        }

        callback(
          undefined,
          job.result(prime));
      };
      job.run();
    }

    function generatePrimeSync(size, options = kEmptyObject) {
      validateInt32(size, 'size', 1);

      const job = createRandomPrimeJob(kCryptoJobSync, size, options);
      const { 0: err, 1: prime } = job.run();
      if (err)
        throw err;
      return job.result(prime);
    }

    const numberToHexCharCode = (number) => (number < 10 ? 48 : 87) + number;

    function arrayBufferToUnsignedBigInt(buf) {
      const length = ArrayBufferPrototypeGetByteLength(buf);
      const chars = Array(length * 2);
      const view = new DataView(buf);

      for (let i = 0; i < length; i++) {
        const val = DataViewPrototypeGetUint8(view, i);
        chars[2 * i] = numberToHexCharCode(val >> 4);
        chars[2 * i + 1] = numberToHexCharCode(val & 0xf);
      }

      return BigInt(`0x${StringFromCharCodeApply(chars)}`);
    }

    function unsignedBigIntToBuffer(bigint, name) {
      if (bigint < 0) {
        throw new ERR_OUT_OF_RANGE(name, '>= 0', bigint);
      }

      const hex = BigIntPrototypeToString(bigint, 16);
      const padded = StringPrototypePadStart(hex, hex.length + (hex.length % 2), 0);
      return Buffer.from(padded, 'hex');
    }

    function checkPrime(candidate, options = kEmptyObject, callback) {
      if (typeof candidate === 'bigint')
        candidate = unsignedBigIntToBuffer(candidate, 'candidate');
      if (!isAnyArrayBuffer(candidate) && !isArrayBufferView(candidate)) {
        throw new ERR_INVALID_ARG_TYPE(
          'candidate',
          [
            'ArrayBuffer',
            'TypedArray',
            'Buffer',
            'DataView',
            'bigint',
          ],
          candidate,
        );
      }
      if (typeof options === 'function') {
        callback = options;
        options = kEmptyObject;
      }
      validateFunction(callback, 'callback');
      validateObject(options, 'options');
      let {
        checks = 0,
      } = options;

      validateInt32(checks, 'options.checks', 0);

      checks += 0;

      const job = new CheckPrimeJob(kCryptoJobAsync, candidate, checks);
      job.ondone = callback;
      job.run();
    }

    function checkPrimeSync(candidate, options = kEmptyObject) {
      if (typeof candidate === 'bigint')
        candidate = unsignedBigIntToBuffer(candidate, 'candidate');
      if (!isAnyArrayBuffer(candidate) && !isArrayBufferView(candidate)) {
        throw new ERR_INVALID_ARG_TYPE(
          'candidate',
          [
            'ArrayBuffer',
            'TypedArray',
            'Buffer',
            'DataView',
            'bigint',
          ],
          candidate,
        );
      }
      validateObject(options, 'options');
      let {
        checks = 0,
      } = options;

      validateInt32(checks, 'options.checks', 0);

      checks += 0;

      const job = new CheckPrimeJob(kCryptoJobSync, candidate, checks);
      const { 0: err, 1: result } = job.run();
      if (err)
        throw err;

      return result;
    }

    module.exports = {
      checkPrime,
      checkPrimeSync,
      randomBytes,
      randomFill,
      randomFillSync,
      randomInt,
      getRandomValues,
      randomUUID,
      randomUUIDv7,
      generatePrime,
      generatePrimeSync,
    };
  },

  "internal/crypto/scrypt": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeCall,
    } = primordials;

    const { Buffer } = require('buffer');

    const {
      ScryptJob,
      kCryptoJobAsync,
      kCryptoJobSync,
    } = internalBinding('crypto');

    const {
      validateFunction,
      validateInteger,
      validateInt32,
      validateUint32,
    } = require('internal/validators');

    const {
      codes: {
        ERR_CRYPTO_SCRYPT_NOT_SUPPORTED,
        ERR_INCOMPATIBLE_OPTION_PAIR,
      },
    } = require('internal/errors');

    const {
      getArrayBufferOrView,
    } = require('internal/crypto/util');

    const defaults = {
      N: 16384,
      r: 8,
      p: 1,
      maxmem: 32 << 20,
    };

    function scrypt(password, salt, keylen, options, callback = defaults) {
      if (callback === defaults) {
        callback = options;
        options = defaults;
      }

      options = check(password, salt, keylen, options);
      const { N, r, p, maxmem } = options;
      ({ password, salt, keylen } = options);

      validateFunction(callback, 'callback');

      const job = new ScryptJob(
        kCryptoJobAsync, password, salt, N, r, p, maxmem, keylen);

      job.ondone = (error, result) => {
        if (error !== undefined)
          return FunctionPrototypeCall(callback, job, error);
        const buf = Buffer.from(result);
        return FunctionPrototypeCall(callback, job, null, buf);
      };

      job.run();
    }

    function scryptSync(password, salt, keylen, options = defaults) {
      options = check(password, salt, keylen, options);
      const { N, r, p, maxmem } = options;
      ({ password, salt, keylen } = options);
      const job = new ScryptJob(
        kCryptoJobSync, password, salt, N, r, p, maxmem, keylen);
      const { 0: err, 1: result } = job.run();

      if (err !== undefined)
        throw err;

      return Buffer.from(result);
    }

    function check(password, salt, keylen, options) {
      if (ScryptJob === undefined)
        throw new ERR_CRYPTO_SCRYPT_NOT_SUPPORTED();

      password = getArrayBufferOrView(password, 'password');
      salt = getArrayBufferOrView(salt, 'salt');
      validateInt32(keylen, 'keylen', 0);

      keylen += 0;

      let { N, r, p, maxmem } = defaults;
      if (options && options !== defaults) {
        const has_N = options.N !== undefined;
        if (has_N) {
          N = options.N;
          validateUint32(N, 'N');
        }
        if (options.cost !== undefined) {
          if (has_N) throw new ERR_INCOMPATIBLE_OPTION_PAIR('N', 'cost');
          N = options.cost;
          validateUint32(N, 'cost');
        }
        const has_r = (options.r !== undefined);
        if (has_r) {
          r = options.r;
          validateUint32(r, 'r');
        }
        if (options.blockSize !== undefined) {
          if (has_r) throw new ERR_INCOMPATIBLE_OPTION_PAIR('r', 'blockSize');
          r = options.blockSize;
          validateUint32(r, 'blockSize');
        }
        const has_p = options.p !== undefined;
        if (has_p) {
          p = options.p;
          validateUint32(p, 'p');
        }
        if (options.parallelization !== undefined) {
          if (has_p) throw new ERR_INCOMPATIBLE_OPTION_PAIR('p', 'parallelization');
          p = options.parallelization;
          validateUint32(p, 'parallelization');
        }
        if (options.maxmem !== undefined) {
          maxmem = options.maxmem;
          validateInteger(maxmem, 'maxmem', 0);
        }
        if (N === 0) N = defaults.N;
        if (r === 0) r = defaults.r;
        if (p === 0) p = defaults.p;
        if (maxmem === 0) maxmem = defaults.maxmem;
      }

      return { password, salt, keylen, N, r, p, maxmem };
    }

    module.exports = {
      scrypt,
      scryptSync,
    };
  },

  "internal/crypto/sig": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeCall,
      ObjectSetPrototypeOf,
    } = primordials;

    const {
      codes: {
        ERR_CRYPTO_SIGN_KEY_REQUIRED,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
      },
    } = require('internal/errors');

    const {
      validateFunction,
      validateEncoding,
      validateString,
    } = require('internal/validators');

    const {
      Sign: _Sign,
      SignJob,
      Verify: _Verify,
      kCryptoJobAsync,
      kCryptoJobSync,
      kSigEncDER,
      kSigEncP1363,
      kSignJobModeSign,
      kSignJobModeVerify,
    } = internalBinding('crypto');

    const {
      getArrayBufferOrView,
      kHandle,
    } = require('internal/crypto/util');

    const {
      preparePrivateKey,
      preparePublicOrPrivateKey,
    } = require('internal/crypto/keys');

    const { Writable } = require('stream');

    const { Buffer } = require('buffer');

    const {
      isArrayBufferView,
    } = require('internal/util/types');

    const constants = internalBinding('constants').crypto;

    function Sign(algorithm, options) {
      if (!(this instanceof Sign))
        return new Sign(algorithm, options);
      validateString(algorithm, 'algorithm');
      this[kHandle] = new _Sign();
      this[kHandle].init(algorithm);

      FunctionPrototypeCall(Writable, this, options);
    }

    ObjectSetPrototypeOf(Sign.prototype, Writable.prototype);
    ObjectSetPrototypeOf(Sign, Writable);

    Sign.prototype._write = function _write(chunk, encoding, callback) {
      this.update(chunk, encoding);
      callback();
    };

    Sign.prototype.update = function update(data, encoding) {
      if (typeof data === 'string') {
        validateEncoding(data, encoding);
      } else if (!isArrayBufferView(data)) {
        throw new ERR_INVALID_ARG_TYPE(
          'data', ['string', 'Buffer', 'TypedArray', 'DataView'], data);
      }

      this[kHandle].update(data, encoding);
      return this;
    };

    function getPadding(options) {
      return getIntOption('padding', options);
    }

    function getSaltLength(options) {
      let saltLength = getIntOption('saltLength', options);
      if (options.padding === constants.RSA_PKCS1_PSS_PADDING && saltLength === undefined) {
        saltLength = constants.RSA_PSS_SALTLEN_MAX_SIGN;
      }
      return saltLength;
    }

    function getDSASignatureEncoding(options) {
      if (typeof options === 'object') {
        const { dsaEncoding = 'der' } = options;
        if (dsaEncoding === 'der')
          return kSigEncDER;
        else if (dsaEncoding === 'ieee-p1363')
          return kSigEncP1363;
        throw new ERR_INVALID_ARG_VALUE('options.dsaEncoding', dsaEncoding);
      }

      return kSigEncDER;
    }

    function getContext(options) {
      if (options?.context === undefined) {
        return undefined;
      }

      if (!isArrayBufferView(options.context)) {
        throw new ERR_INVALID_ARG_TYPE(
          'options.context', ['Buffer', 'TypedArray', 'DataView'], options.context);
      }

      return options.context;
    }

    function getIntOption(name, options) {
      const value = options[name];
      if (value !== undefined) {
        if (value === value >> 0) {
          return value;
        }
        throw new ERR_INVALID_ARG_VALUE(`options.${name}`, value);
      }
      return undefined;
    }

    Sign.prototype.sign = function sign(privateKey, encoding) {
      if (!privateKey)
        throw new ERR_CRYPTO_SIGN_KEY_REQUIRED();

      const { data, format, type, passphrase, namedCurve } =
        preparePrivateKey(privateKey, 'privateKey');

      const rsaPadding = getPadding(privateKey);
      const pssSaltLength = getSaltLength(privateKey);

      const dsaSigEnc = getDSASignatureEncoding(privateKey);

      const ret = this[kHandle].sign(data, format, type,
                                     passphrase, namedCurve,
                                     rsaPadding,
                                     pssSaltLength, dsaSigEnc);

      if (encoding && encoding !== 'buffer')
        return ret.toString(encoding);

      return ret;
    };

    function signOneShot(algorithm, data, key, callback) {
      if (algorithm != null)
        validateString(algorithm, 'algorithm');

      if (callback !== undefined)
        validateFunction(callback, 'callback');

      data = getArrayBufferOrView(data, 'data');

      if (!key)
        throw new ERR_CRYPTO_SIGN_KEY_REQUIRED();

      const rsaPadding = getPadding(key);
      const pssSaltLength = getSaltLength(key);

      const dsaSigEnc = getDSASignatureEncoding(key);

      const context = getContext(key);

      const {
        data: keyData,
        format: keyFormat,
        type: keyType,
        passphrase: keyPassphrase,
        namedCurve: keyNamedCurve,
      } = preparePrivateKey(key);

      const job = new SignJob(
        callback ? kCryptoJobAsync : kCryptoJobSync,
        kSignJobModeSign,
        keyData,
        keyFormat,
        keyType,
        keyPassphrase,
        keyNamedCurve,
        data,
        algorithm,
        pssSaltLength,
        rsaPadding,
        dsaSigEnc,
        context,
        undefined);

      if (!callback) {
        const { 0: err, 1: signature } = job.run();
        if (err !== undefined)
          throw err;

        return Buffer.from(signature);
      }

      job.ondone = (error, signature) => {
        if (error) return FunctionPrototypeCall(callback, job, error);
        FunctionPrototypeCall(callback, job, null, Buffer.from(signature));
      };
      job.run();
    }

    function Verify(algorithm, options) {
      if (!(this instanceof Verify))
        return new Verify(algorithm, options);
      validateString(algorithm, 'algorithm');
      this[kHandle] = new _Verify();
      this[kHandle].init(algorithm);

      FunctionPrototypeCall(Writable, this, options);
    }

    ObjectSetPrototypeOf(Verify.prototype, Writable.prototype);
    ObjectSetPrototypeOf(Verify, Writable);

    Verify.prototype._write = Sign.prototype._write;
    Verify.prototype.update = Sign.prototype.update;

    Verify.prototype.verify = function verify(key, signature, sigEncoding) {
      const {
        data,
        format,
        type,
        passphrase,
        namedCurve,
      } = preparePublicOrPrivateKey(key, 'key');

      const rsaPadding = getPadding(key);
      const pssSaltLength = getSaltLength(key);

      const dsaSigEnc = getDSASignatureEncoding(key);

      signature = getArrayBufferOrView(signature, 'signature', sigEncoding);

      return this[kHandle].verify(data, format, type,
                                  passphrase, namedCurve,
                                  signature,
                                  rsaPadding, pssSaltLength, dsaSigEnc);
    };

    function verifyOneShot(algorithm, data, key, signature, callback) {
      if (algorithm != null)
        validateString(algorithm, 'algorithm');

      if (callback !== undefined)
        validateFunction(callback, 'callback');

      data = getArrayBufferOrView(data, 'data');

      const rsaPadding = getPadding(key);
      const pssSaltLength = getSaltLength(key);

      const dsaSigEnc = getDSASignatureEncoding(key);

      const context = getContext(key);

      signature = getArrayBufferOrView(signature, 'signature');

      const {
        data: keyData,
        format: keyFormat,
        type: keyType,
        passphrase: keyPassphrase,
        namedCurve: keyNamedCurve,
      } = preparePublicOrPrivateKey(key);

      const job = new SignJob(
        callback ? kCryptoJobAsync : kCryptoJobSync,
        kSignJobModeVerify,
        keyData,
        keyFormat,
        keyType,
        keyPassphrase,
        keyNamedCurve,
        data,
        algorithm,
        pssSaltLength,
        rsaPadding,
        dsaSigEnc,
        context,
        signature);

      if (!callback) {
        const { 0: err, 1: result } = job.run();
        if (err !== undefined)
          throw err;

        return result;
      }

      job.ondone = (error, result) => {
        if (error) return FunctionPrototypeCall(callback, job, error);
        FunctionPrototypeCall(callback, job, null, result);
      };
      job.run();
    }

    module.exports = {
      Sign,
      signOneShot,
      Verify,
      verifyOneShot,
    };
  },

  "internal/crypto/util": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayBufferIsView,
      ArrayBufferPrototypeGetByteLength,
      ArrayBufferPrototypeGetDetached,
      ArrayPrototypeIncludes,
      ArrayPrototypePush,
      ArrayPrototypeSlice,
      BigInt,
      DataViewPrototypeGetBuffer,
      DataViewPrototypeGetByteLength,
      DataViewPrototypeGetByteOffset,
      MathFloor,
      MathMin,
      Number,
      ObjectDefineProperty,
      ObjectEntries,
      ObjectKeys,
      ObjectPrototypeHasOwnProperty,
      ObjectSetPrototypeOf,
      PromisePrototypeThen,
      PromiseReject,
      PromiseWithResolvers,
      SafeMap,
      SafeSet,
      StringPrototypeCharCodeAt,
      StringPrototypeStartsWith,
      StringPrototypeToUpperCase,
      Symbol,
      TypedArrayPrototypeGetBuffer,
      TypedArrayPrototypeGetByteLength,
      TypedArrayPrototypeGetByteOffset,
      TypedArrayPrototypeGetLength,
      Uint8Array,
    } = primordials;

    const {
      getCiphers: _getCiphers,
      getCurves: _getCurves,
      getHashes: _getHashes,
      getMacs: _getMacs,
      setEngine: _setEngine,
      secureHeapUsed: _secureHeapUsed,
      getCachedAliases,
      getCachedMacAliases,
      getOpenSSLSecLevelCrypto: getOpenSSLSecLevel,
      kKeyVariantAES_OCB_128: hasAesOcbMode,
      Argon2Job,
      getFipsCrypto,
      getFipsCryptoGeneration,
      KmacJob,
      isKeyAlgorithmAvailable,
    } = internalBinding('crypto');

    let fips;
    let fipsGeneration;
    function isFips() {
      const generation = getFipsCryptoGeneration();
      if (fipsGeneration !== generation) {
        fips = getFipsCrypto() === 1;
        fipsGeneration = generation;
      }
      return fips;
    }

    const { getOptionValue } = require('internal/options');

    const {
      crypto: {
        ENGINE_METHOD_ALL,
      },
    } = internalBinding('constants');

    const normalizeHashName = require('internal/crypto/hashnames');

    const {
      codes: {
        ERR_CRYPTO_CUSTOM_ENGINE_NOT_SUPPORTED,
        ERR_CRYPTO_ENGINE_UNKNOWN,
        ERR_INVALID_ARG_TYPE,
      },
      hideStackFrames,
    } = require('internal/errors');

    const {
      validateArray,
      validateNumber,
      validateString,
    } = require('internal/validators');

    const { Buffer } = require('buffer');

    const {
      emitExperimentalWarning,
      filterDuplicateStrings,
      lazyDOMException,
      setOwnProperty,
    } = require('internal/util');

    const {
      namespace: {
        isBuildingSnapshot,
        addSerializeCallback,
      },
    } = require('internal/v8/startup_snapshot');

    const {
      isDataView,
      isArrayBuffer,
      isArrayBufferView,
      isAnyArrayBuffer,
      isPromise,
    } = require('internal/util/types');

    const kHandle = Symbol('kHandle');

    function toBuf(val, encoding) {
      if (typeof val === 'string') {
        if (encoding === 'buffer')
          encoding = 'utf8';
        return Buffer.from(val, encoding);
      }
      return val;
    }

    let _hashCache;
    let _macCache;
    if (isBuildingSnapshot()) {
      addSerializeCallback(() => {
        fips = undefined;
        fipsGeneration = undefined;
        supportedAlgorithmsGeneration = undefined;
        _hashCache = undefined;
        _macCache = undefined;
      });
    }

    function getHashCache() {
      while (_hashCache === undefined) {
        const generation = getFipsCryptoGeneration();
        const cache = getCachedAliases();
        if (generation !== getFipsCryptoGeneration()) continue;
        _hashCache = cache;
      }
      return _hashCache;
    }

    function getMacCache() {
      while (_macCache === undefined) {
        const generation = getFipsCryptoGeneration();
        const cache = getCachedMacAliases();
        if (generation !== getFipsCryptoGeneration()) continue;
        _macCache = cache;
      }
      return _macCache;
    }

    function cachedArrayByFipsGeneration(fn, onRefresh) {
      let result;
      let generation;
      if (isBuildingSnapshot()) {
        addSerializeCallback(() => {
          result = undefined;
          generation = undefined;
        });
      }

      return () => {
        while (true) {
          const current = getFipsCryptoGeneration();
          if (result === undefined || generation !== current) {
            const next = fn();
            if (current !== getFipsCryptoGeneration()) continue;
            result = next;
            generation = current;
            if (onRefresh !== undefined) onRefresh();
          }
          return ArrayPrototypeSlice(result);
        }
      };
    }

    function getCachedHashId(algorithm) {
      const result = getHashCache()[algorithm];
      return result === undefined ? -1 : result;
    }

    function getCachedMacId(algorithm) {
      const result = getMacCache()[algorithm];
      return result === undefined ? -1 : result;
    }

    const getCiphers = cachedArrayByFipsGeneration(
      () => filterDuplicateStrings(_getCiphers()));
    const getHashes = cachedArrayByFipsGeneration(
      () => filterDuplicateStrings(_getHashes()),
      () => {
        _hashCache = undefined;
      });
    const getMacs = cachedArrayByFipsGeneration(
      () => filterDuplicateStrings(_getMacs(), true),
      () => {
        _macCache = undefined;
      });

    const getCurves = cachedArrayByFipsGeneration(
      () => filterDuplicateStrings(_getCurves()));

    function setEngine(id, flags) {
      validateString(id, 'id');
      if (flags)
        validateNumber(flags, 'flags');
      flags = flags >>> 0;

      if (flags === 0)
        flags = ENGINE_METHOD_ALL;

      if (typeof _setEngine !== 'function')
        throw new ERR_CRYPTO_CUSTOM_ENGINE_NOT_SUPPORTED();
      if (!_setEngine(id, flags))
        throw new ERR_CRYPTO_ENGINE_UNKNOWN(id);
    }

    const getArrayBufferOrView = hideStackFrames((buffer, name, encoding) => {
      if (isAnyArrayBuffer(buffer))
        return buffer;
      if (typeof buffer === 'string') {
        if (encoding === 'buffer')
          encoding = 'utf8';
        return Buffer.from(buffer, encoding);
      }
      if (!isArrayBufferView(buffer)) {
        throw new ERR_INVALID_ARG_TYPE.HideStackFramesError(
          name,
          [
            'string',
            'ArrayBuffer',
            'Buffer',
            'TypedArray',
            'DataView',
          ],
          buffer,
        );
      }
      return buffer;
    });

    const kMaxBufferLength = (2 ** 31) - 1;

    const kNamedCurveAliases = {
      'P-256': 'prime256v1',
      'P-384': 'secp384r1',
      'P-521': 'secp521r1',
    };

    const kAlgorithmDefinitions = {
      'AES-CBC': {
        'generateKey': 'AesKeyGenParams',
        'exportKey': null,
        'importKey': null,
        'encrypt': 'AesCbcParams',
        'decrypt': 'AesCbcParams',
        'get key length': 'AesDerivedKeyParams',
      },
      'AES-CTR': {
        'generateKey': 'AesKeyGenParams',
        'exportKey': null,
        'importKey': null,
        'encrypt': 'AesCtrParams',
        'decrypt': 'AesCtrParams',
        'get key length': 'AesDerivedKeyParams',
      },
      'AES-GCM': {
        'generateKey': 'AesKeyGenParams',
        'exportKey': null,
        'importKey': null,
        'encrypt': 'AeadParams',
        'decrypt': 'AeadParams',
        'get key length': 'AesDerivedKeyParams',
      },
      'AES-KW': {
        'generateKey': 'AesKeyGenParams',
        'exportKey': null,
        'importKey': null,
        'get key length': 'AesDerivedKeyParams',
        'wrapKey': null,
        'unwrapKey': null,
      },
      'AES-OCB': {
        'generateKey': 'AesKeyGenParams',
        'exportKey': null,
        'importKey': null,
        'encrypt': 'AeadParams',
        'decrypt': 'AeadParams',
        'get key length': 'AesDerivedKeyParams',
      },
      'Argon2d': {
        'deriveBits': 'Argon2Params',
        'get key length': null,
        'importKey': null,
      },
      'Argon2i': {
        'deriveBits': 'Argon2Params',
        'get key length': null,
        'importKey': null,
      },
      'Argon2id': {
        'deriveBits': 'Argon2Params',
        'get key length': null,
        'importKey': null,
      },
      'ChaCha20-Poly1305': {
        'generateKey': null,
        'exportKey': null,
        'importKey': null,
        'encrypt': 'AeadParams',
        'decrypt': 'AeadParams',
        'get key length': null,
      },
      'cSHAKE128': { 'digest': 'CShakeParams' },
      'cSHAKE256': { 'digest': 'CShakeParams' },
      'KT128': { 'digest': 'KangarooTwelveParams' },
      'KT256': { 'digest': 'KangarooTwelveParams' },
      'TurboSHAKE128': { 'digest': 'TurboShakeParams' },
      'TurboSHAKE256': { 'digest': 'TurboShakeParams' },
      'ECDH': {
        'generateKey': 'EcKeyGenParams',
        'exportKey': null,
        'importKey': 'EcKeyImportParams',
        'deriveBits': 'EcdhKeyDeriveParams',
      },
      'ECDSA': {
        'generateKey': 'EcKeyGenParams',
        'exportKey': null,
        'importKey': 'EcKeyImportParams',
        'sign': 'EcdsaParams',
        'verify': 'EcdsaParams',
      },
      'Ed25519': {
        'generateKey': null,
        'exportKey': null,
        'importKey': null,
        'sign': null,
        'verify': null,
      },
      'Ed448': {
        'generateKey': null,
        'exportKey': null,
        'importKey': null,
        'sign': 'ContextParams',
        'verify': 'ContextParams',
      },
      'HKDF': {
        'importKey': null,
        'deriveBits': 'HkdfParams',
        'get key length': null,
      },
      'HMAC': {
        'generateKey': 'HmacKeyGenParams',
        'exportKey': null,
        'importKey': 'HmacImportParams',
        'sign': null,
        'verify': null,
        'get key length': 'HmacImportParams',
      },
      'KMAC128': {
        'generateKey': 'KmacKeyGenParams',
        'exportKey': null,
        'importKey': 'KmacImportParams',
        'sign': 'KmacParams',
        'verify': 'KmacParams',
        'get key length': 'KmacImportParams',
      },
      'KMAC256': {
        'generateKey': 'KmacKeyGenParams',
        'exportKey': null,
        'importKey': 'KmacImportParams',
        'sign': 'KmacParams',
        'verify': 'KmacParams',
        'get key length': 'KmacImportParams',
      },
      'ML-DSA-44': {
        'generateKey': null,
        'exportKey': null,
        'importKey': null,
        'sign': 'ContextParams',
        'verify': 'ContextParams',
      },
      'ML-DSA-65': {
        'generateKey': null,
        'exportKey': null,
        'importKey': null,
        'sign': 'ContextParams',
        'verify': 'ContextParams',
      },
      'ML-DSA-87': {
        'generateKey': null,
        'exportKey': null,
        'importKey': null,
        'sign': 'ContextParams',
        'verify': 'ContextParams',
      },
      'ML-KEM-512': {
        'generateKey': null,
        'exportKey': null,
        'importKey': null,
        'encapsulate': null,
        'decapsulate': null,
        'get shared key length': null,
      },
      'ML-KEM-768': {
        'generateKey': null,
        'exportKey': null,
        'importKey': null,
        'encapsulate': null,
        'decapsulate': null,
        'get shared key length': null,
      },
      'ML-KEM-1024': {
        'generateKey': null,
        'exportKey': null,
        'importKey': null,
        'encapsulate': null,
        'decapsulate': null,
        'get shared key length': null,
      },
      'MLKEM768-P256': {
        'generateKey': null,
        'exportKey': null,
        'importKey': null,
        'encapsulate': null,
        'decapsulate': null,
        'get shared key length': null,
      },
      'MLKEM768-X25519': {
        'generateKey': null,
        'exportKey': null,
        'importKey': null,
        'encapsulate': null,
        'decapsulate': null,
        'get shared key length': null,
      },
      'MLKEM1024-P384': {
        'generateKey': null,
        'exportKey': null,
        'importKey': null,
        'encapsulate': null,
        'decapsulate': null,
        'get shared key length': null,
      },
      'PBKDF2': {
        'importKey': null,
        'deriveBits': 'Pbkdf2Params',
        'get key length': null,
      },
      'RSA-OAEP': {
        'generateKey': 'RsaHashedKeyGenParams',
        'exportKey': null,
        'importKey': 'RsaHashedImportParams',
        'encrypt': 'RsaOaepParams',
        'decrypt': 'RsaOaepParams',
      },
      'RSA-PSS': {
        'generateKey': 'RsaHashedKeyGenParams',
        'exportKey': null,
        'importKey': 'RsaHashedImportParams',
        'sign': 'RsaPssParams',
        'verify': 'RsaPssParams',
      },
      'RSASSA-PKCS1-v1_5': {
        'generateKey': 'RsaHashedKeyGenParams',
        'exportKey': null,
        'importKey': 'RsaHashedImportParams',
        'sign': null,
        'verify': null,
      },
      'SHA-1': { 'digest': null },
      'SHA-256': { 'digest': null },
      'SHA-384': { 'digest': null },
      'SHA-512': { 'digest': null },
      'SHA3-256': { 'digest': null },
      'SHA3-384': { 'digest': null },
      'SHA3-512': { 'digest': null },
      'X25519': {
        'generateKey': null,
        'exportKey': null,
        'importKey': null,
        'deriveBits': 'EcdhKeyDeriveParams',
      },
      'X448': {
        'generateKey': null,
        'exportKey': null,
        'importKey': null,
        'deriveBits': 'EcdhKeyDeriveParams',
      },
    };

    function has(algorithms, name) {
      return ArrayPrototypeIncludes(algorithms, name);
    }

    function getConditionalAlgorithms() {
      const mlKem768 = isKeyAlgorithmAvailable('ML-KEM-768');
      const mlKem1024 = isKeyAlgorithmAvailable('ML-KEM-1024');
      const ciphers = getCiphers();
      const hashes = getHashes();
      const macs = getMacs();

      const fips = isFips();

      return {
        'AES-OCB': !!hasAesOcbMode &&
          (has(ciphers, 'aes-128-ocb') ||
           has(ciphers, 'aes-192-ocb') ||
           has(ciphers, 'aes-256-ocb')),
        'Argon2d': !!Argon2Job && !fips,
        'Argon2i': !!Argon2Job && !fips,
        'Argon2id': !!Argon2Job && !fips,
        'ChaCha20-Poly1305': process.features.openssl_is_boringssl ||
          has(ciphers, 'chacha20-poly1305'),
        'cSHAKE128': has(hashes, 'shake128'),
        'cSHAKE256': has(hashes, 'shake256'),
        'Ed25519': isKeyAlgorithmAvailable('Ed25519'),
        'Ed448': isKeyAlgorithmAvailable('Ed448'),
        'KMAC128': !!KmacJob && has(macs, 'kmac128'),
        'KMAC256': !!KmacJob && has(macs, 'kmac256'),
        'KT128': !fips,
        'KT256': !fips,
        'ML-DSA-44': isKeyAlgorithmAvailable('ML-DSA-44'),
        'ML-DSA-65': isKeyAlgorithmAvailable('ML-DSA-65'),
        'ML-DSA-87': isKeyAlgorithmAvailable('ML-DSA-87'),
        'ML-KEM-512': isKeyAlgorithmAvailable('ML-KEM-512'),
        'ML-KEM-768': mlKem768,
        'ML-KEM-1024': mlKem1024,
        'MLKEM768-P256': !fips && mlKem768 &&
          (!process.features.openssl_is_boringssl ||
            (has(hashes, 'sha3-256') &&
             has(hashes, 'shake256'))),
        'MLKEM768-X25519': !fips && mlKem768 &&
          (!process.features.openssl_is_boringssl ||
            (has(hashes, 'sha3-256') &&
             has(hashes, 'shake256'))),
        'MLKEM1024-P384': !fips && mlKem1024 &&
          (!process.features.openssl_is_boringssl ||
            (has(hashes, 'sha3-256') &&
             has(hashes, 'shake256'))),
        'SHA-1': has(hashes, 'sha1'),
        'SHA-256': has(hashes, 'sha256'),
        'SHA-384': has(hashes, 'sha384'),
        'SHA-512': has(hashes, 'sha512'),
        'SHA3-256': has(hashes, 'sha3-256'),
        'SHA3-384': has(hashes, 'sha3-384'),
        'SHA3-512': has(hashes, 'sha3-512'),
        'TurboSHAKE128': !fips,
        'TurboSHAKE256': !fips,
        'X25519': isKeyAlgorithmAvailable('X25519'),
        'X448': isKeyAlgorithmAvailable('X448'),
      };
    }

    const experimentalAlgorithms = [
      'AES-OCB',
      'Argon2d',
      'Argon2i',
      'Argon2id',
      'ChaCha20-Poly1305',
      'cSHAKE128',
      'cSHAKE256',
      'Ed448',
      'KMAC128',
      'KMAC256',
      'ML-DSA-44',
      'ML-DSA-65',
      'ML-DSA-87',
      'ML-KEM-512',
      'ML-KEM-768',
      'ML-KEM-1024',
      'MLKEM768-P256',
      'MLKEM768-X25519',
      'MLKEM1024-P384',
      'SHA3-256',
      'SHA3-384',
      'SHA3-512',
      'TurboSHAKE128',
      'TurboSHAKE256',
      'KT128',
      'KT256',
      'X448',
    ];

    function createSupportedAlgorithms(algorithmDefs) {
      const conditionalAlgorithms = getConditionalAlgorithms();

      const result = {};
      const nameMap = {};

      const algorithmEntries = ObjectEntries(algorithmDefs);
      for (let i = 0; i < algorithmEntries.length; i++) {
        const { 0: algorithmName, 1: operations } = algorithmEntries[i];

        if (ObjectPrototypeHasOwnProperty(conditionalAlgorithms, algorithmName) &&
            !conditionalAlgorithms[algorithmName]) {
          continue;
        }

        const operationEntries = ObjectEntries(operations);
        for (let j = 0; j < operationEntries.length; j++) {
          const { 0: operation, 1: dict } = operationEntries[j];
          result[operation] ||= {};
          nameMap[operation] ||= new SafeMap();
          nameMap[operation].set(StringPrototypeToUpperCase(algorithmName), algorithmName);

          if (ArrayPrototypeIncludes(experimentalAlgorithms, algorithmName)) {
            ObjectDefineProperty(result[operation], algorithmName, {
              get() {
                emitExperimentalWarning(`The ${algorithmName} Web Crypto API algorithm`);
                return dict;
              },
              __proto__: null,
              enumerable: true,
            });
          } else {
            result[operation][algorithmName] = dict;
          }
        }
      }

      const operations = ObjectKeys(result);
      for (let i = 0; i < operations.length; i++) {
        ObjectSetPrototypeOf(result[operations[i]], null);
      }
      ObjectSetPrototypeOf(result, null);
      ObjectSetPrototypeOf(nameMap, null);

      return { algorithms: result, nameMap };
    }

    let supportedAlgorithms;
    let supportedAlgorithmsGeneration;
    function getSupportedAlgorithms() {
      const generation = getFipsCryptoGeneration();
      if (supportedAlgorithmsGeneration !== generation) {
        supportedAlgorithms = createSupportedAlgorithms(kAlgorithmDefinitions);
        supportedAlgorithmsGeneration = generation;
      }
      return supportedAlgorithms;
    }

    const simpleAlgorithmDictionaries = {
      AesCbcParams: { iv: 'BufferSource' },
      AesCtrParams: { counter: 'BufferSource' },
      AeadParams: { iv: 'BufferSource', additionalData: 'BufferSource' },

      RsaHashedKeyGenParams: { hash: 'HashAlgorithmIdentifier', publicExponent: 'BufferSource' },
      EcKeyGenParams: {},
      HmacKeyGenParams: { hash: 'HashAlgorithmIdentifier' },
      RsaPssParams: {},
      EcdsaParams: { hash: 'HashAlgorithmIdentifier' },
      HmacImportParams: { hash: 'HashAlgorithmIdentifier' },
      HkdfParams: {
        hash: 'HashAlgorithmIdentifier',
        salt: 'BufferSource',
        info: 'BufferSource',
      },
      ContextParams: { context: 'BufferSource' },
      Pbkdf2Params: { hash: 'HashAlgorithmIdentifier', salt: 'BufferSource' },
      RsaOaepParams: { label: 'BufferSource' },
      RsaHashedImportParams: { hash: 'HashAlgorithmIdentifier' },
      EcKeyImportParams: {},
      CShakeParams: {
        functionName: 'BufferSource',
        customization: 'BufferSource',
      },
      Argon2Params: {
        associatedData: 'BufferSource',
        nonce: 'BufferSource',
        secretValue: 'BufferSource',
      },
      KmacParams: {
        customization: 'BufferSource',
      },
      KangarooTwelveParams: {
        customization: 'BufferSource',
      },
      TurboShakeParams: {},
    };

    const simpleAlgorithmDictionaryEntries =
      ObjectEntries(simpleAlgorithmDictionaries);
    for (let i = 0; i < simpleAlgorithmDictionaryEntries.length; i++) {
      const { 0: name, 1: types } = simpleAlgorithmDictionaryEntries[i];
      simpleAlgorithmDictionaries[name] = { keys: ObjectKeys(types), types };
    }

    ObjectSetPrototypeOf(simpleAlgorithmDictionaries, null);

    function validateMaxBufferLength(data, name, max = kMaxBufferLength) {
      if (getBufferSourceByteLength(data) > max) {
        throw lazyDOMException(
          `${name} must be at most ${max} bytes`,
          'OperationError');
      }
    }

    function validateKmacKeyLength(length) {
      if (length < 32 || length % 8 !== 0)
        throw lazyDOMException('Invalid key length', 'NotSupportedError');
    }

    function numBitsToBytes(length) {
      return MathFloor(length / 8) + MathFloor((7 + (length % 8)) / 8);
    }

    function truncateToBitLength(length, bytes) {
      const lengthBytes = numBitsToBytes(length);
      const isView = ArrayBufferIsView(bytes);
      const byteView = isView ?
        new Uint8Array(
          getDataViewOrTypedArrayBuffer(bytes),
          getDataViewOrTypedArrayByteOffset(bytes),
          MathMin(lengthBytes, getDataViewOrTypedArrayByteLength(bytes)),
        ) :
        new Uint8Array(bytes, 0,
                       MathMin(lengthBytes, ArrayBufferPrototypeGetByteLength(bytes)));
      const result = new Uint8Array(byteView);

      const remainder = length % 8;
      if (remainder !== 0)
        result[lengthBytes - 1] &= (0xff << (8 - remainder)) & 0xff;

      return result;
    }

    let webidl;

    const kNormalizeAlgorithmOpts = {
      prefix: 'Failed to normalize algorithm',
      context: 'passed algorithm',
    };

    function normalizeAlgorithm(algorithm, op) {
      if (typeof algorithm === 'string')
        return normalizeAlgorithm({ name: algorithm }, op);

      webidl ??= require('internal/crypto/webidl');

      const initialAlg = webidl.converters.Algorithm(algorithm,
                                                     kNormalizeAlgorithmOpts);
      const { algorithms, nameMap } = getSupportedAlgorithms();
      const registeredAlgorithms = algorithms[op];

      let algName = initialAlg.name;

      const canonicalName = nameMap[op]?.get(
        StringPrototypeToUpperCase(algName));
      if (canonicalName === undefined)
        throw lazyDOMException('Unrecognized algorithm name', 'NotSupportedError');

      if (algName !== canonicalName) {
        for (let i = 0; i < algName.length; i++) {
          if (StringPrototypeCharCodeAt(algName, i) > 0x7f)
            throw lazyDOMException('Unrecognized algorithm name', 'NotSupportedError');
        }
      }

      algName = canonicalName;
      const desiredType = registeredAlgorithms[algName];

      if (desiredType === null)
        return { name: algName };

      const normalizedAlgorithm = webidl.algorithmConverters[desiredType](
        algorithm,
        kNormalizeAlgorithmOpts,
      );

      normalizedAlgorithm.name = algName;

      const dictMeta = simpleAlgorithmDictionaries[desiredType];
      if (dictMeta) {
        const { keys: dictKeys, types: dictTypes } = dictMeta;
        for (let i = 0; i < dictKeys.length; i++) {
          const member = dictKeys[i];
          const idlType = dictTypes[member];
          const idlValue = normalizedAlgorithm[member];

          if (idlType === 'BufferSource' && idlValue) {
            normalizedAlgorithm[member] = new Uint8Array(
              getBufferSourceBytes(idlValue),
            );
          } else if (idlType === 'HashAlgorithmIdentifier') {
            const hash = normalizeAlgorithm(idlValue, 'digest');
            if (!StringPrototypeStartsWith(hash.name, 'SHA')) {
              throw lazyDOMException(
                `Only SHA hashes are supported in ${desiredType}`, 'NotSupportedError');
            }
            normalizedAlgorithm[member] = hash;
          } else if (idlType === 'AlgorithmIdentifier') {

            throw lazyDOMException('Not implemented.', 'NotSupportedError');
          }
        }
      }

      return normalizedAlgorithm;
    }

    function validateAlgorithm(algorithm, op) {

      if (op === 'get key length' && algorithm.name === 'HMAC')
        return;
      webidl ??= require('internal/crypto/webidl');
      const desiredType = getSupportedAlgorithms().algorithms[op]?.[algorithm.name];
      webidl.validators[desiredType]?.(algorithm);
    }

    function getDataViewOrTypedArrayBuffer(V) {
      return isDataView(V) ?
        DataViewPrototypeGetBuffer(V) : TypedArrayPrototypeGetBuffer(V);
    }

    function getDataViewOrTypedArrayByteOffset(V) {
      return isDataView(V) ?
        DataViewPrototypeGetByteOffset(V) : TypedArrayPrototypeGetByteOffset(V);
    }

    function getDataViewOrTypedArrayByteLength(V) {
      return isDataView(V) ?
        DataViewPrototypeGetByteLength(V) : TypedArrayPrototypeGetByteLength(V);
    }

    function getBufferSourceByteLength(V) {

      if (!ArrayBufferIsView(V))
        return ArrayBufferPrototypeGetByteLength(V);
      if (!isDataView(V))
        return TypedArrayPrototypeGetByteLength(V);
      const buffer = DataViewPrototypeGetBuffer(V);
      if (isArrayBuffer(buffer) && ArrayBufferPrototypeGetDetached(buffer))
        return 0;
      return DataViewPrototypeGetByteLength(V);
    }

    function getBufferSourceBytes(V) {
      if (!ArrayBufferIsView(V)) {
        const length = ArrayBufferPrototypeGetByteLength(V);
        if (length === 0 && ArrayBufferPrototypeGetDetached(V))
          return new Uint8Array(0);
        return new Uint8Array(V, 0, length);
      }

      let buffer;
      let offset;
      let length;
      if (isDataView(V)) {
        buffer = DataViewPrototypeGetBuffer(V);
        if (isArrayBuffer(buffer) && ArrayBufferPrototypeGetDetached(buffer))
          return new Uint8Array(0);
        offset = DataViewPrototypeGetByteOffset(V);
        length = DataViewPrototypeGetByteLength(V);
      } else {
        buffer = TypedArrayPrototypeGetBuffer(V);
        offset = TypedArrayPrototypeGetByteOffset(V);
        length = TypedArrayPrototypeGetByteLength(V);
        if (length === 0 && isArrayBuffer(buffer) &&
            ArrayBufferPrototypeGetDetached(buffer))
          return new Uint8Array(0);
      }
      return new Uint8Array(buffer, offset, length);
    }

    function getOptionalByteLength(V) {
      return V === undefined ? 0 : TypedArrayPrototypeGetByteLength(V);
    }

    function hasAnyNotIn(set, checks) {
      for (const s of set)
        if (!ArrayPrototypeIncludes(checks, s))
          return true;
      return false;
    }

    const validateByteSource = hideStackFrames((val, name) => {
      val = toBuf(val);

      if (isAnyArrayBuffer(val) || isArrayBufferView(val))
        return val;

      throw new ERR_INVALID_ARG_TYPE.HideStackFramesError(
        name,
        [
          'string',
          'ArrayBuffer',
          'TypedArray',
          'DataView',
          'Buffer',
        ],
        val);
    });

    function jobPromise(getJob) {
      try {
        return getJob().run();
      } catch (err) {
        return PromiseReject(lazyDOMException(
          'The operation failed for an operation-specific reason',
          { name: 'OperationError', cause: err }));
      }
    }

    function prepareWebCryptoResult(value) {
      if ((value === null || typeof value !== 'object') &&
          typeof value !== 'function') {
        return false;
      }
      if (isPromise(value) || ObjectPrototypeHasOwnProperty(value, 'then'))
        return false;
      setOwnProperty(value, 'then', undefined);
      return true;
    }

    function cleanupWebCryptoResult(value) {
      delete value.then;
    }

    function resolveWebCryptoResult(resolve, value) {
      const shouldCleanupResult = prepareWebCryptoResult(value);
      try {
        resolve(value);
      } finally {
        if (shouldCleanupResult)
          cleanupWebCryptoResult(value);
      }
    }

    function settleJobPromise(handler, resolve, reject, value, isRejected) {
      try {
        if (typeof handler === 'function') {
          resolveWebCryptoResult(resolve, handler(value));
        } else if (isRejected) {
          reject(value);
        } else {
          resolveWebCryptoResult(resolve, value);
        }
      } catch (err) {
        reject(err);
      }
    }

    function jobPromiseThen(promise, onFulfilled, onRejected) {
      const {
        promise: resultPromise,
        resolve,
        reject,
      } = PromiseWithResolvers();
      setOwnProperty(promise, 'constructor', undefined);
      PromisePrototypeThen(
        promise,
        (value) => settleJobPromise(onFulfilled, resolve, reject, value, false),
        (value) => settleJobPromise(onRejected, resolve, reject, value, true));
      return resultPromise;
    }

    function bigIntArrayToUnsignedInt(input) {
      let result = 0;
      const length = TypedArrayPrototypeGetLength(input);

      for (let n = 0; n < length; ++n) {
        const n_reversed = length - n - 1;
        if (n_reversed >= 4 && input[n]) {
          throw lazyDOMException(
            'algorithm.publicExponent must fit in an unsigned 32-bit integer',
            'OperationError');
        }
        result |= input[n] << 8 * n_reversed;
      }

      return result >>> 0;
    }

    function bigIntArrayToUnsignedBigInt(input) {
      let result = 0n;
      const length = TypedArrayPrototypeGetLength(input);

      for (let n = 0; n < length; ++n) {
        const n_reversed = length - n - 1;
        result |= BigInt(input[n]) << 8n * BigInt(n_reversed);
      }

      return result;
    }

    function getStringOption(options, key) {
      let value;
      if (options && (value = options[key]) != null)
        validateString(value, `options.${key}`);
      return value;
    }

    const kCanonicalUsageOrder = [
      'encrypt', 'decrypt',
      'sign', 'verify',
      'deriveKey', 'deriveBits',
      'wrapKey', 'unwrapKey',
      'encapsulateKey', 'encapsulateBits',
      'decapsulateKey', 'decapsulateBits',
    ];

    const kUsageMasks = {
      __proto__: null,
    };
    const kUsageByMask = {
      __proto__: null,
    };

    for (let n = 0; n < kCanonicalUsageOrder.length; n++) {
      const usage = kCanonicalUsageOrder[n];
      const mask = 1 << n;
      kUsageMasks[usage] = mask;
      kUsageByMask[mask] = usage;
    }

    function toUsagesSet(usages) {
      const usagesSet = new SafeSet();
      for (let n = 0; n < usages.length; n++) {
        usagesSet.add(usages[n]);
      }
      return usagesSet;
    }

    function getUsagesMask(usageSet) {

      if (usageSet.size === 0) return 0;
      let mask = 0;
      for (const usage of usageSet) {
        mask |= kUsageMasks[usage];
      }
      return mask;
    }

    function hasUsage(mask, usage) {
      return (mask & kUsageMasks[usage]) !== 0;
    }

    function getUsagesFromMask(mask) {

      if (mask === 0) return [];

      if ((mask & (mask - 1)) === 0) {
        return [kUsageByMask[mask]];
      }

      const result = [];
      for (let n = 0; n < kCanonicalUsageOrder.length; n++) {
        if (mask & (1 << n))
          ArrayPrototypePush(result, kCanonicalUsageOrder[n]);
      }
      return result;
    }

    function getBlockSize(name) {
      switch (name) {
        case 'SHA-1':

        case 'SHA-256':
          return 512;
        case 'SHA-384':

        case 'SHA-512':
          return 1024;
        case 'SHA3-256':

        case 'SHA3-384':

        case 'SHA3-512':

          throw lazyDOMException('Explicit algorithm length member is required', 'NotSupportedError');
      }
    }

    function validateKeyOps(keyOps, usagesSet) {
      if (keyOps === undefined) return;
      validateArray(keyOps, 'keyData.key_ops');
      let keyOpsMask = 0;
      const seen = new SafeSet();
      for (let n = 0; n < keyOps.length; n++) {
        const op = keyOps[n];
        if (seen.has(op))
          throw lazyDOMException('Duplicate key operation', 'DataError');
        seen.add(op);
        const opMask = kUsageMasks[op];

        if (opMask === undefined)
          continue;
        keyOpsMask |= opMask;

      }

      if (usagesSet !== undefined) {
        const usagesMask = getUsagesMask(usagesSet);
        if ((keyOpsMask & usagesMask) !== usagesMask) {
          throw lazyDOMException(
            'Key operations and usage mismatch',
            'DataError');
        }
      }
    }

    function secureHeapUsed() {
      const val = _secureHeapUsed();
      if (val === undefined)
        return { total: 0, used: 0, utilization: 0, min: 0 };
      const used = Number(_secureHeapUsed());
      const total = Number(getOptionValue('--secure-heap'));
      const min = Number(getOptionValue('--secure-heap-min'));
      const utilization = used / total;
      return { total, used, utilization, min };
    }

    module.exports = {
      getArrayBufferOrView,
      getBufferSourceByteLength,
      getBufferSourceBytes,
      getCiphers,
      getCurves,
      getDataViewOrTypedArrayBuffer,
      getHashes,
      getMacs,
      getOptionalByteLength,
      kHandle,
      setEngine,
      toBuf,

      kNamedCurveAliases,
      get kSupportedAlgorithms() {
        return getSupportedAlgorithms().algorithms;
      },
      isFips,
      normalizeAlgorithm,
      normalizeHashName,
      hasAnyNotIn,
      validateByteSource,
      validateKeyOps,
      validateAlgorithm,
      jobPromise,
      jobPromiseThen,
      cleanupWebCryptoResult,
      prepareWebCryptoResult,
      validateKmacKeyLength,
      resolveWebCryptoResult,
      validateMaxBufferLength,
      numBitsToBytes,
      truncateToBitLength,
      bigIntArrayToUnsignedBigInt,
      bigIntArrayToUnsignedInt,
      getBlockSize,
      getStringOption,
      getUsagesMask,
      getUsagesFromMask,
      toUsagesSet,
      hasUsage,
      secureHeapUsed,
      getCachedHashId,
      getHashCache,
      getCachedMacId,
      getMacCache,
      getOpenSSLSecLevel,
    };
  },
}, {
  "internal/worker": () => ({ ownsProcessState: true }),
  "internal/v8/startup_snapshot": () => ({
    namespace: { addSerializeCallback() {}, isBuildingSnapshot: () => false },
  }),
});

module.exports = load("crypto");
