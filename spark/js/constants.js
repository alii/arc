"use strict";

// node's lib/constants.js, every kind of constant in one object

const { os, fs, crypto } = require("spark:internal").internalBinding("constants");

const all = {
  __proto__: null,
  ...os.dlopen,
  ...os.errno,
  ...os.priority,
  ...os.signals,
  ...fs,
};
const names = new Set(Object.keys(crypto));
for (const name of names) {
  Object.defineProperty(all, name, { get: () => crypto[name], enumerable: true });
}
// node:crypto adds this one, and finds out what it is only when it's read
if (!names.has("defaultCipherList")) {
  Object.defineProperty(all, "defaultCipherList", {
    get: () => require("node:crypto").constants.defaultCipherList,
    enumerable: true,
  });
}

module.exports = Object.freeze(all);
