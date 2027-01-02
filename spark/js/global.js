"use strict";

const loop = require("spark:loop");
const { validateFunction } = require("spark:errors");

function queueMicrotask(callback) {
  validateFunction(callback, "callback");
  loop.enqueueMicrotask(callback);
}

module.exports = { global: globalThis, queueMicrotask };
