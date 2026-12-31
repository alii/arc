"use strict";

const internal = require("spark:internal");
const { codes } = internal.load("internal/errors");

const names = [
  "ChildProcess", "exec", "execFile", "execFileSync", "execSync", "fork",
  "spawn", "spawnSync",
];
for (const name of names) {
  exports[name] = function () {
    throw new codes.ERR_FEATURE_UNAVAILABLE_ON_PLATFORM(`child_process.${name}`);
  };
}
