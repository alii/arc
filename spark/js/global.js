"use strict";

const internal = require("spark:internal");

function queueMicrotask(callback) {
  internal.queueMicrotask(callback);
}

module.exports = { global: globalThis, queueMicrotask };
