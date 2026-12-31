"use strict";

// node's lib/constants.js, every kind of constant in one object

const { os, fs, crypto } = require("spark:internal").internalBinding("constants");

module.exports = Object.freeze({
  __proto__: null,
  ...os.dlopen,
  ...os.errno,
  ...os.priority,
  ...os.signals,
  ...fs,
  ...crypto,
});
