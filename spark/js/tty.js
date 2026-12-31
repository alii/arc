"use strict";

// node's tty, over the terminals of spark:handles

const internal = require("spark:internal");
require("spark:handles");

const load = internal.port(require, {
  "tty": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      NumberIsInteger,
      ObjectSetPrototypeOf,
    } = primordials;

    const net = require('net');
    const {
      TTY,
      UV_TTY_MODE_IO,
      UV_TTY_MODE_NORMAL,
      UV_TTY_MODE_RAW_VT,
      isTTY,
    } = internalBinding('tty_wrap');
    const {
      ErrnoException,
      codes: {
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_FD,
        ERR_TTY_INIT_FAILED,
      },
    } = require('internal/errors');
    const {
      getColorDepth,
      hasColors,
    } = require('internal/tty');

    let readline;

    function isatty(fd) {
      return NumberIsInteger(fd) && fd >= 0 && fd <= 2147483647 &&
             isTTY(fd);
    }

    function ReadStream(fd, options) {
      if (!(this instanceof ReadStream))
        return new ReadStream(fd, options);
      if (fd >> 0 !== fd || fd < 0)
        throw new ERR_INVALID_FD(fd);

      const ctx = {};
      const tty = new TTY(fd, ctx);
      if (ctx.code !== undefined) {
        throw new ERR_TTY_INIT_FAILED(ctx);
      }

      net.Socket.call(this, {
        readableHighWaterMark: 0,
        handle: tty,
        manualStart: true,
        ...options,
      });

      this.isRaw = false;
      this.rawMode = false;
      this.isTTY = true;
    }

    ObjectSetPrototypeOf(ReadStream.prototype, net.Socket.prototype);
    ObjectSetPrototypeOf(ReadStream, net.Socket);

    ReadStream.prototype.setRawMode = function(mode) {
      let rawMode;
      if (mode === 'io' || mode === 'raw') {
        rawMode = mode;
      } else if (typeof mode === 'string') {
        throw new ERR_INVALID_ARG_VALUE(
          'mode', mode, "must be true, false, 'raw', or 'io'");
      } else {
        rawMode = mode ? 'raw' : false;
      }
      let ttyMode = UV_TTY_MODE_NORMAL;
      if (rawMode === 'io') {
        ttyMode = UV_TTY_MODE_IO;
      } else if (rawMode === 'raw') {
        ttyMode = UV_TTY_MODE_RAW_VT;
      }
      const err = this._handle?.setRawMode(ttyMode);
      if (err) {
        this.emit('error', new ErrnoException(err, 'setRawMode'));
        return this;
      }
      this.isRaw = rawMode !== false;
      this.rawMode = rawMode;
      return this;
    };

    function WriteStream(fd) {
      if (!(this instanceof WriteStream))
        return new WriteStream(fd);
      if (fd >> 0 !== fd || fd < 0)
        throw new ERR_INVALID_FD(fd);

      const ctx = {};
      const tty = new TTY(fd, ctx);
      if (ctx.code !== undefined) {
        throw new ERR_TTY_INIT_FAILED(ctx);
      }

      net.Socket.call(this, {
        readableHighWaterMark: 0,
        handle: tty,
        manualStart: true,
      });

      this._handle.setBlocking(true);

      const winSize = [0, 0];
      const err = this._handle.getWindowSize(winSize);
      if (!err) {
        this.columns = winSize[0];
        this.rows = winSize[1];
      }
    }

    ObjectSetPrototypeOf(WriteStream.prototype, net.Socket.prototype);
    ObjectSetPrototypeOf(WriteStream, net.Socket);

    WriteStream.prototype.isTTY = true;

    WriteStream.prototype.getColorDepth = getColorDepth;

    WriteStream.prototype.hasColors = hasColors;

    WriteStream.prototype._refreshSize = function() {
      const oldCols = this.columns;
      const oldRows = this.rows;
      const winSize = [0, 0];
      const err = this._handle.getWindowSize(winSize);
      if (err) {
        this.emit('error', new ErrnoException(err, 'getWindowSize'));
        return;
      }
      const { 0: newCols, 1: newRows } = winSize;
      if (oldCols !== newCols || oldRows !== newRows) {
        this.columns = newCols;
        this.rows = newRows;
        this.emit('resize');
      }
    };

    WriteStream.prototype.cursorTo = function(x, y, callback) {
      if (readline === undefined) readline = require('readline');
      return readline.cursorTo(this, x, y, callback);
    };
    WriteStream.prototype.moveCursor = function(dx, dy, callback) {
      if (readline === undefined) readline = require('readline');
      return readline.moveCursor(this, dx, dy, callback);
    };
    WriteStream.prototype.clearLine = function(dir, callback) {
      if (readline === undefined) readline = require('readline');
      return readline.clearLine(this, dir, callback);
    };
    WriteStream.prototype.clearScreenDown = function(callback) {
      if (readline === undefined) readline = require('readline');
      return readline.clearScreenDown(this, callback);
    };
    WriteStream.prototype.getWindowSize = function() {
      return [this.columns, this.rows];
    };

    module.exports = { isatty, ReadStream, WriteStream };
  },
});

module.exports = load("tty");
