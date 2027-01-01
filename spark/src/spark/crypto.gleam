import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:crypto, with node's own files over spark:crypto_binding
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:crypto",
    source: js.crypto,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal", "spark:crypto_binding", "spark:crypto_jobs",
      "spark:domexception", "node:buffer", "node:stream", "node:string_decoder",
      "node:url",
    ],
    optional: [],
    exports: [
      "Certificate", "Cipheriv", "Decipheriv", "DiffieHellman",
      "DiffieHellmanGroup", "ECDH", "Hash", "Hmac", "KeyObject", "Sign",
      "Verify", "X509Certificate", "argon2", "argon2Sync", "checkPrime",
      "checkPrimeSync", "constants", "createCipheriv", "createDecipheriv",
      "createDiffieHellman", "createDiffieHellmanGroup", "createECDH",
      "createHash", "createHmac", "createMac", "createPrivateKey",
      "createPublicKey", "createSecretKey", "createSign", "createVerify",
      "decapsulate", "diffieHellman", "encapsulate", "generateKey",
      "generateKeyPair", "generateKeyPairSync", "generateKeySync",
      "generatePrime", "generatePrimeSync", "getCipherInfo", "getCiphers",
      "getCurves", "getDiffieHellman", "getFips", "getHashes", "getMacs",
      "getRandomValues", "hash", "hkdf", "hkdfSync", "parsePKCS12", "pbkdf2",
      "pbkdf2Sync", "privateDecrypt", "privateEncrypt", "publicDecrypt",
      "publicEncrypt", "randomBytes", "randomFill", "randomFillSync",
      "randomInt", "randomUUID", "randomUUIDv7", "scrypt", "scryptSync",
      "secureHeapUsed", "setEngine", "setFips", "sign", "subtle",
      "timingSafeEqual", "verify", "webcrypto",
    ],
    globals: [],
  )
}

/// the web's crypto global, which only loads once a program uses it
pub fn web_builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:webcrypto",
    source: js.webcrypto,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal", "spark:encoding", "node:crypto"],
    optional: [],
    exports: [],
    globals: ["Crypto", "CryptoKey", "SubtleCrypto", "crypto"],
  )
}
