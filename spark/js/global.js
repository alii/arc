"use strict";

function queueMicrotask(callback) {
  require("spark:internal").queueMicrotask(callback);
}

module.exports = { global: globalThis, queueMicrotask };
