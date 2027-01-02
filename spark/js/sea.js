"use strict";

// node:sea is for programs that are built into their executable. One that spark
// runs never is, so there's nothing in it to read

const internal = require("spark:internal");
const { validateString } = internal.load("internal/validators");

const notInOne = () => {
  const { ERR_NOT_IN_SINGLE_EXECUTABLE_APPLICATION } = internal.load("internal/errors").codes;
  return new ERR_NOT_IN_SINGLE_EXECUTABLE_APPLICATION();
};

function isSea() {
  return false;
}

function getRawAsset(key) {
  validateString(key, "key");
  throw notInOne();
}

function getAsset(key, encoding) {
  if (encoding !== undefined) validateString(encoding, "encoding");
  return getRawAsset(key);
}

function getAssetAsBlob(key, options) {
  return getRawAsset(key);
}

function getAssetKeys() {
  throw notInOne();
}

module.exports = { isSea, getAsset, getRawAsset, getAssetAsBlob, getAssetKeys };
