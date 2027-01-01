"use strict";

// the stream module holds this file, so we load it to make the file findable
require("node:stream");
module.exports = require("spark:internal").find("stream/consumers");
