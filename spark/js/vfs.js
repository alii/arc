"use strict";

// node's node:vfs: file systems that live in memory, in a zip archive or in a
// folder, which node:fs and the module loader see once they're mounted

const internal = require("spark:internal");
const loop = require("spark:loop");

// a program in one executable, which spark doesn't make
internal.addBinding("sea", () => ({
  isSea: () => false,
  isVfsEnabled: () => false,
  isVfsArchiveEnabled: () => false,
  isExperimentalSeaWarningNeeded: () => false,
  getAsset() {},
  getAssetKeys: () => [],
}));

const load = internal.port(require, {
  "internal/vfs/errors": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ErrorCaptureStackTrace,
    } = primordials;

    const {
      UVException,
    } = require('internal/errors');

    const {
      UV_ENOENT,
      UV_ENOTDIR,
      UV_ENOTEMPTY,
      UV_EISDIR,
      UV_EBADF,
      UV_EEXIST,
      UV_EROFS,
      UV_EINVAL,
      UV_ELOOP,
      UV_EACCES,
      UV_EBUSY,
      UV_EXDEV,
    } = internalBinding('uv');

    function createENOENT(syscall, path) {
      const err = new UVException({
        errno: UV_ENOENT,
        syscall,
        path,
      });
      ErrorCaptureStackTrace(err, createENOENT);
      return err;
    }

    function createENOTDIR(syscall, path) {
      const err = new UVException({
        errno: UV_ENOTDIR,
        syscall,
        path,
      });
      ErrorCaptureStackTrace(err, createENOTDIR);
      return err;
    }

    function createENOTEMPTY(syscall, path) {
      const err = new UVException({
        errno: UV_ENOTEMPTY,
        syscall,
        path,
      });
      ErrorCaptureStackTrace(err, createENOTEMPTY);
      return err;
    }

    function createEISDIR(syscall, path) {
      const err = new UVException({
        errno: UV_EISDIR,
        syscall,
        path,
      });
      ErrorCaptureStackTrace(err, createEISDIR);
      return err;
    }

    function createEBADF(syscall) {
      const err = new UVException({
        errno: UV_EBADF,
        syscall,
      });
      ErrorCaptureStackTrace(err, createEBADF);
      return err;
    }

    function createEEXIST(syscall, path) {
      const err = new UVException({
        errno: UV_EEXIST,
        syscall,
        path,
      });
      ErrorCaptureStackTrace(err, createEEXIST);
      return err;
    }

    function createEROFS(syscall, path) {
      const err = new UVException({
        errno: UV_EROFS,
        syscall,
        path,
      });
      ErrorCaptureStackTrace(err, createEROFS);
      return err;
    }

    function createEINVAL(syscall, path) {
      const err = new UVException({
        errno: UV_EINVAL,
        syscall,
        path,
      });
      ErrorCaptureStackTrace(err, createEINVAL);
      return err;
    }

    function createELOOP(syscall, path) {
      const err = new UVException({
        errno: UV_ELOOP,
        syscall,
        path,
      });
      ErrorCaptureStackTrace(err, createELOOP);
      return err;
    }

    function createEACCES(syscall, path) {
      const err = new UVException({
        errno: UV_EACCES,
        syscall,
        path,
      });
      ErrorCaptureStackTrace(err, createEACCES);
      return err;
    }

    function createEBUSY(syscall, path) {
      const err = new UVException({
        errno: UV_EBUSY,
        syscall,
        path,
      });
      ErrorCaptureStackTrace(err, createEBUSY);
      return err;
    }

    function createEXDEV(syscall, path) {
      const err = new UVException({
        errno: UV_EXDEV,
        syscall,
        path,
      });
      ErrorCaptureStackTrace(err, createEXDEV);
      return err;
    }

    module.exports = {
      createENOENT,
      createENOTDIR,
      createENOTEMPTY,
      createEISDIR,
      createEBADF,
      createEEXIST,
      createEROFS,
      createEINVAL,
      createELOOP,
      createEACCES,
      createEBUSY,
      createEXDEV,
    };
  },

  "internal/vfs/stats": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      BigInt,
      BigInt64Array,
      DateNow,
      Float64Array,
      MathCeil,
      MathFloor,
    } = primordials;

    const {
      fs: {
        S_IFDIR,
        S_IFREG,
        S_IFLNK,
      },
    } = internalBinding('constants');

    const { getStatsFromBinding } = require('internal/fs/utils');
    const { kEmptyObject } = require('internal/util');

    const kDefaultBlockSize = 4096;

    const kVfsDev = 4085;

    let inoCounter = 1;

    const statsArray = new Float64Array(18);
    const bigintStatsArray = new BigInt64Array(18);

    function msToTimeSpec(ms) {
      const sec = MathFloor(ms / 1000);
      const nsec = (ms % 1000) * 1_000_000;
      return { sec, nsec };
    }

    function fillBigIntStatsArray(
      dev, mode, nlink, uid, gid, rdev, blksize, ino,
      size, blocks, atime, mtime, ctime, birthtime,
    ) {
      bigintStatsArray[0] = BigInt(dev);
      bigintStatsArray[1] = BigInt(mode);
      bigintStatsArray[2] = BigInt(nlink);
      bigintStatsArray[3] = BigInt(uid);
      bigintStatsArray[4] = BigInt(gid);
      bigintStatsArray[5] = BigInt(rdev);
      bigintStatsArray[6] = BigInt(blksize);
      bigintStatsArray[7] = BigInt(ino);
      bigintStatsArray[8] = BigInt(size);
      bigintStatsArray[9] = BigInt(blocks);
      bigintStatsArray[10] = BigInt(atime.sec);
      bigintStatsArray[11] = BigInt(atime.nsec);
      bigintStatsArray[12] = BigInt(mtime.sec);
      bigintStatsArray[13] = BigInt(mtime.nsec);
      bigintStatsArray[14] = BigInt(ctime.sec);
      bigintStatsArray[15] = BigInt(ctime.nsec);
      bigintStatsArray[16] = BigInt(birthtime.sec);
      bigintStatsArray[17] = BigInt(birthtime.nsec);
      return getStatsFromBinding(bigintStatsArray);
    }

    function createFileStats(size, options = kEmptyObject) {
      const now = DateNow();
      const mode = (options.mode ?? 0o644) | S_IFREG;
      const nlink = options.nlink ?? 1;
      const uid = options.uid ?? (process.getuid?.() ?? 0);
      const gid = options.gid ?? (process.getgid?.() ?? 0);
      const atimeMs = options.atimeMs ?? now;
      const mtimeMs = options.mtimeMs ?? now;
      const ctimeMs = options.ctimeMs ?? now;
      const birthtimeMs = options.birthtimeMs ?? now;
      const blocks = MathCeil(size / 512);
      const ino = inoCounter++;

      const atime = msToTimeSpec(atimeMs);
      const mtime = msToTimeSpec(mtimeMs);
      const ctime = msToTimeSpec(ctimeMs);
      const birthtime = msToTimeSpec(birthtimeMs);

      if (options.bigint) {
        return fillBigIntStatsArray(
          kVfsDev, mode, nlink, uid, gid, 0, kDefaultBlockSize, ino,
          size, blocks, atime, mtime, ctime, birthtime,
        );
      }

      statsArray[0] = kVfsDev;
      statsArray[1] = mode;
      statsArray[2] = nlink;
      statsArray[3] = uid;
      statsArray[4] = gid;
      statsArray[5] = 0;
      statsArray[6] = kDefaultBlockSize;
      statsArray[7] = ino;
      statsArray[8] = size;
      statsArray[9] = blocks;
      statsArray[10] = atime.sec;
      statsArray[11] = atime.nsec;
      statsArray[12] = mtime.sec;
      statsArray[13] = mtime.nsec;
      statsArray[14] = ctime.sec;
      statsArray[15] = ctime.nsec;
      statsArray[16] = birthtime.sec;
      statsArray[17] = birthtime.nsec;

      return getStatsFromBinding(statsArray);
    }

    function createDirectoryStats(options = kEmptyObject) {
      const now = DateNow();
      const mode = (options.mode ?? 0o755) | S_IFDIR;
      const uid = options.uid ?? (process.getuid?.() ?? 0);
      const gid = options.gid ?? (process.getgid?.() ?? 0);
      const atimeMs = options.atimeMs ?? now;
      const mtimeMs = options.mtimeMs ?? now;
      const ctimeMs = options.ctimeMs ?? now;
      const birthtimeMs = options.birthtimeMs ?? now;
      const ino = inoCounter++;

      const atime = msToTimeSpec(atimeMs);
      const mtime = msToTimeSpec(mtimeMs);
      const ctime = msToTimeSpec(ctimeMs);
      const birthtime = msToTimeSpec(birthtimeMs);

      if (options.bigint) {
        return fillBigIntStatsArray(
          kVfsDev, mode, 1, uid, gid, 0, kDefaultBlockSize, ino,
          kDefaultBlockSize, 8, atime, mtime, ctime, birthtime,
        );
      }

      statsArray[0] = kVfsDev;
      statsArray[1] = mode;
      statsArray[2] = 1;
      statsArray[3] = uid;
      statsArray[4] = gid;
      statsArray[5] = 0;
      statsArray[6] = kDefaultBlockSize;
      statsArray[7] = ino;
      statsArray[8] = kDefaultBlockSize;
      statsArray[9] = 8;
      statsArray[10] = atime.sec;
      statsArray[11] = atime.nsec;
      statsArray[12] = mtime.sec;
      statsArray[13] = mtime.nsec;
      statsArray[14] = ctime.sec;
      statsArray[15] = ctime.nsec;
      statsArray[16] = birthtime.sec;
      statsArray[17] = birthtime.nsec;

      return getStatsFromBinding(statsArray);
    }

    function createSymlinkStats(size, options = kEmptyObject) {
      const now = DateNow();
      const mode = (options.mode ?? 0o777) | S_IFLNK;
      const uid = options.uid ?? (process.getuid?.() ?? 0);
      const gid = options.gid ?? (process.getgid?.() ?? 0);
      const atimeMs = options.atimeMs ?? now;
      const mtimeMs = options.mtimeMs ?? now;
      const ctimeMs = options.ctimeMs ?? now;
      const birthtimeMs = options.birthtimeMs ?? now;
      const blocks = MathCeil(size / 512);
      const ino = inoCounter++;

      const atime = msToTimeSpec(atimeMs);
      const mtime = msToTimeSpec(mtimeMs);
      const ctime = msToTimeSpec(ctimeMs);
      const birthtime = msToTimeSpec(birthtimeMs);

      if (options.bigint) {
        return fillBigIntStatsArray(
          kVfsDev, mode, 1, uid, gid, 0, kDefaultBlockSize, ino,
          size, blocks, atime, mtime, ctime, birthtime,
        );
      }

      statsArray[0] = kVfsDev;
      statsArray[1] = mode;
      statsArray[2] = 1;
      statsArray[3] = uid;
      statsArray[4] = gid;
      statsArray[5] = 0;
      statsArray[6] = kDefaultBlockSize;
      statsArray[7] = ino;
      statsArray[8] = size;
      statsArray[9] = blocks;
      statsArray[10] = atime.sec;
      statsArray[11] = atime.nsec;
      statsArray[12] = mtime.sec;
      statsArray[13] = mtime.nsec;
      statsArray[14] = ctime.sec;
      statsArray[15] = ctime.nsec;
      statsArray[16] = birthtime.sec;
      statsArray[17] = birthtime.nsec;

      return getStatsFromBinding(statsArray);
    }

    function createZeroStats(options) {
      const zero = { sec: 0, nsec: 0 };

      if (options?.bigint) {
        return fillBigIntStatsArray(
          0, 0, 0, 0, 0, 0, 0, 0,
          0, 0, zero, zero, zero, zero,
        );
      }

      statsArray[0] = 0;
      statsArray[1] = 0;
      statsArray[2] = 0;
      statsArray[3] = 0;
      statsArray[4] = 0;
      statsArray[5] = 0;
      statsArray[6] = 0;
      statsArray[7] = 0;
      statsArray[8] = 0;
      statsArray[9] = 0;
      statsArray[10] = 0;
      statsArray[11] = 0;
      statsArray[12] = 0;
      statsArray[13] = 0;
      statsArray[14] = 0;
      statsArray[15] = 0;
      statsArray[16] = 0;
      statsArray[17] = 0;

      return getStatsFromBinding(statsArray);
    }

    module.exports = {
      createFileStats,
      createDirectoryStats,
      createSymlinkStats,
      createZeroStats,
    };
  },

  "internal/vfs/router": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeJoin,
      NumberIsInteger,
      StringPrototypeCharCodeAt,
      StringPrototypeSplit,
    } = primordials;

    const { relative, resolve, sep, toNamespacedPath } = require('path');

    let vfsRoot;
    let normalizedVfsRoot;

    function getVfsRoot() {
      vfsRoot ??= require('os').devNull + sep + 'vfs';
      return vfsRoot;
    }

    function getNormalizedVfsRoot() {
      normalizedVfsRoot ??= toNamespacedPath(resolve(getVfsRoot()));
      return normalizedVfsRoot;
    }

    function getLayerRoot(layerId) {
      return getVfsRoot() + sep + layerId;
    }

    function getLayerIdFromPath(normalizedPath) {
      const start = getNormalizedVfsRoot().length + 1;
      let id = 0;
      let i = start;
      const len = normalizedPath.length;
      if (i >= len) return -1;
      for (; i < len; i++) {
        const c = StringPrototypeCharCodeAt(normalizedPath, i);
        if (c === 47 || c === 92) break;
        if (c < 48 || c > 57) return -1;
        id = id * 10 + (c - 48);
      }
      if (i === start) return -1;
      return id;
    }

    function isLayerId(segment) {
      const n = +segment;
      return NumberIsInteger(n) && n >= 0 && `${n}` === segment;
    }

    function getRelativePath(normalizedPath, mountPoint) {
      if (normalizedPath === mountPoint) {
        return '/';
      }
      const rel = relative(mountPoint, normalizedPath);
      const segments = StringPrototypeSplit(rel, sep);
      return '/' + ArrayPrototypeJoin(segments, '/');
    }

    module.exports = {
      getLayerIdFromPath,
      getLayerRoot,
      getNormalizedVfsRoot,
      getRelativePath,
      getVfsRoot,
      isLayerId,
    };
  },

  "internal/vfs/provider": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ERR_METHOD_NOT_IMPLEMENTED,
    } = require('internal/errors').codes;

    const {
      createEROFS,
      createEEXIST,
      createEACCES,
    } = require('internal/vfs/errors');

    const {
      fs: {
        R_OK,
        W_OK,
        X_OK,
        COPYFILE_EXCL,
      },
    } = internalBinding('constants');

    class VirtualProvider {

      get readonly() {
        return false;
      }

      get supportsSymlinks() {
        return false;
      }

      get supportsWatch() {
        return false;
      }

      async open(path, flags, mode) {
        throw new ERR_METHOD_NOT_IMPLEMENTED('open');
      }

      openSync(path, flags, mode) {
        throw new ERR_METHOD_NOT_IMPLEMENTED('openSync');
      }

      async stat(path, options) {
        throw new ERR_METHOD_NOT_IMPLEMENTED('stat');
      }

      statSync(path, options) {
        throw new ERR_METHOD_NOT_IMPLEMENTED('statSync');
      }

      async lstat(path, options) {

        return this.stat(path, options);
      }

      lstatSync(path, options) {

        return this.statSync(path, options);
      }

      async readdir(path, options) {
        throw new ERR_METHOD_NOT_IMPLEMENTED('readdir');
      }

      readdirSync(path, options) {
        throw new ERR_METHOD_NOT_IMPLEMENTED('readdirSync');
      }

      async mkdir(path, options) {
        if (this.readonly) {
          throw createEROFS('mkdir', path);
        }
        throw new ERR_METHOD_NOT_IMPLEMENTED('mkdir');
      }

      mkdirSync(path, options) {
        if (this.readonly) {
          throw createEROFS('mkdir', path);
        }
        throw new ERR_METHOD_NOT_IMPLEMENTED('mkdirSync');
      }

      async rmdir(path) {
        if (this.readonly) {
          throw createEROFS('rmdir', path);
        }
        throw new ERR_METHOD_NOT_IMPLEMENTED('rmdir');
      }

      rmdirSync(path) {
        if (this.readonly) {
          throw createEROFS('rmdir', path);
        }
        throw new ERR_METHOD_NOT_IMPLEMENTED('rmdirSync');
      }

      async unlink(path) {
        if (this.readonly) {
          throw createEROFS('unlink', path);
        }
        throw new ERR_METHOD_NOT_IMPLEMENTED('unlink');
      }

      unlinkSync(path) {
        if (this.readonly) {
          throw createEROFS('unlink', path);
        }
        throw new ERR_METHOD_NOT_IMPLEMENTED('unlinkSync');
      }

      async rename(oldPath, newPath) {
        if (this.readonly) {
          throw createEROFS('rename', oldPath);
        }
        throw new ERR_METHOD_NOT_IMPLEMENTED('rename');
      }

      renameSync(oldPath, newPath) {
        if (this.readonly) {
          throw createEROFS('rename', oldPath);
        }
        throw new ERR_METHOD_NOT_IMPLEMENTED('renameSync');
      }

      lchownSync(path, uid, gid) {
        return this.chownSync(path, uid, gid);
      }

      async readFile(path, options) {
        const flag = (typeof options === 'object' && options !== null) ?
          (options.flag ?? 'r') : 'r';
        const handle = await this.open(path, flag);
        try {
          return await handle.readFile(options);
        } finally {
          await handle.close();
        }
      }

      readFileSync(path, options) {
        const flag = (typeof options === 'object' && options !== null) ?
          (options.flag ?? 'r') : 'r';
        const handle = this.openSync(path, flag);
        try {
          return handle.readFileSync(options);
        } finally {
          handle.closeSync();
        }
      }

      async writeFile(path, data, options) {
        if (this.readonly) {
          throw createEROFS('open', path);
        }
        const flag = options?.flag ?? 'w';
        const handle = await this.open(path, flag, options?.mode);
        try {
          await handle.writeFile(data, options);
        } finally {
          await handle.close();
        }
      }

      writeFileSync(path, data, options) {
        if (this.readonly) {
          throw createEROFS('open', path);
        }
        const flag = options?.flag ?? 'w';
        const handle = this.openSync(path, flag, options?.mode);
        try {
          handle.writeFileSync(data, options);
        } finally {
          handle.closeSync();
        }
      }

      async appendFile(path, data, options) {
        if (this.readonly) {
          throw createEROFS('open', path);
        }
        const flag = options?.flag ?? 'a';
        const handle = await this.open(path, flag, options?.mode);
        try {
          await handle.writeFile(data, options);
        } finally {
          await handle.close();
        }
      }

      appendFileSync(path, data, options) {
        if (this.readonly) {
          throw createEROFS('open', path);
        }
        const flag = options?.flag ?? 'a';
        const handle = this.openSync(path, flag, options?.mode);
        try {
          handle.writeFileSync(data, options);
        } finally {
          handle.closeSync();
        }
      }

      async exists(path) {
        try {
          await this.stat(path);
          return true;
        } catch {
          return false;
        }
      }

      existsSync(path) {
        try {
          this.statSync(path);
          return true;
        } catch {
          return false;
        }
      }

      async copyFile(src, dest, mode) {
        if (this.readonly) {
          throw createEROFS('copyfile', dest);
        }
        if ((mode & COPYFILE_EXCL) !== 0) {
          if (await this.exists(dest)) {
            throw createEEXIST('copyfile', dest);
          }
        }
        const content = await this.readFile(src);
        await this.writeFile(dest, content);
      }

      copyFileSync(src, dest, mode) {
        if (this.readonly) {
          throw createEROFS('copyfile', dest);
        }
        if ((mode & COPYFILE_EXCL) !== 0) {
          if (this.existsSync(dest)) {
            throw createEEXIST('copyfile', dest);
          }
        }
        const content = this.readFileSync(src);
        this.writeFileSync(dest, content);
      }

      async realpath(path, options) {

        await this.stat(path);
        return path;
      }

      realpathSync(path, options) {

        this.statSync(path);
        return path;
      }

      async access(path, mode) {
        const stats = await this.stat(path);
        this.#checkAccessMode(path, stats, mode);
      }

      accessSync(path, mode) {
        const stats = this.statSync(path);
        this.#checkAccessMode(path, stats, mode);
      }

      #checkAccessMode(path, stats, mode) {
        if (mode == null || mode === 0) return;

        const fileMode = stats.mode & 0o777;

        if ((mode & R_OK) !== 0 && (fileMode & 0o400) === 0) {
          throw createEACCES('access', path);
        }
        if ((mode & W_OK) !== 0 && (fileMode & 0o200) === 0) {
          throw createEACCES('access', path);
        }
        if ((mode & X_OK) !== 0 && (fileMode & 0o100) === 0) {
          throw createEACCES('access', path);
        }
      }

      async link(existingPath, newPath) {
        if (this.readonly) {
          throw createEROFS('link', newPath);
        }
        throw new ERR_METHOD_NOT_IMPLEMENTED('link');
      }

      linkSync(existingPath, newPath) {
        if (this.readonly) {
          throw createEROFS('link', newPath);
        }
        throw new ERR_METHOD_NOT_IMPLEMENTED('linkSync');
      }

      async readlink(path, options) {
        throw new ERR_METHOD_NOT_IMPLEMENTED('readlink');
      }

      readlinkSync(path, options) {
        throw new ERR_METHOD_NOT_IMPLEMENTED('readlinkSync');
      }

      async symlink(target, path, type) {
        if (this.readonly) {
          throw createEROFS('symlink', path);
        }
        throw new ERR_METHOD_NOT_IMPLEMENTED('symlink');
      }

      symlinkSync(target, path, type) {
        if (this.readonly) {
          throw createEROFS('symlink', path);
        }
        throw new ERR_METHOD_NOT_IMPLEMENTED('symlinkSync');
      }

      watch(path, options) {
        throw new ERR_METHOD_NOT_IMPLEMENTED('watch');
      }

      watchAsync(path, options) {
        throw new ERR_METHOD_NOT_IMPLEMENTED('watchAsync');
      }

      watchFile(path, options) {
        throw new ERR_METHOD_NOT_IMPLEMENTED('watchFile');
      }

      unwatchFile(path, listener) {
        throw new ERR_METHOD_NOT_IMPLEMENTED('unwatchFile');
      }
    }

    module.exports = {
      VirtualProvider,
    };
  },

  "internal/vfs/file_handle": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      DateNow,
      MathMax,
      MathMin,
      Number,
      Symbol,
      SymbolAsyncDispose,
      SymbolDispose,
    } = primordials;

    const { Buffer } = require('buffer');
    const {
      codes: {
        ERR_INVALID_STATE,
        ERR_METHOD_NOT_IMPLEMENTED,
      },
    } = require('internal/errors');
    const {
      createEBADF,
    } = require('internal/vfs/errors');
    const { stringToFlags, toUnixTimestamp } = require('internal/fs/utils');
    const { parseFileMode } = require('internal/validators');

    const kPath = Symbol('kPath');
    const kFlags = Symbol('kFlags');
    const kMode = Symbol('kMode');
    const kPosition = Symbol('kPosition');
    const kClosed = Symbol('kClosed');
    const kAccess = Symbol('kAccess');

    const {
      fs: { O_APPEND, O_CREAT, O_EXCL, O_RDONLY, O_RDWR, O_TRUNC, O_WRONLY },
    } = internalBinding('constants');

    function decodeOpenFlags(flags) {
      const bits = typeof flags === 'number' ? flags : stringToFlags(flags);
      const access = bits & (O_RDONLY | O_WRONLY | O_RDWR);
      return {
        __proto__: null,
        readable: access !== O_WRONLY,
        writable: access !== O_RDONLY,
        create: (bits & O_CREAT) !== 0,
        exclusive: (bits & O_EXCL) !== 0,
        truncate: (bits & O_TRUNC) !== 0,
        append: (bits & O_APPEND) !== 0,
      };
    }

    function flagsToString(flags) {
      if (typeof flags !== 'number') return flags;
      const { readable, writable, exclusive, truncate, append } = decodeOpenFlags(flags);
      const plus = readable && writable ? '+' : '';
      const x = exclusive ? 'x' : '';
      if (append) return `a${x}${plus}`;
      if (truncate) return `w${x}${plus}`;
      return writable ? 'r+' : 'r';
    }

    function isCurrentPosition(position) {
      return position === null || position === undefined || position === -1;
    }

    class VirtualFileHandle {

      constructor(path, flags, mode) {
        this[kPath] = path;
        this[kAccess] = decodeOpenFlags(flags);
        this[kFlags] = flagsToString(flags);
        this[kMode] = mode ?? 0o644;
        this[kPosition] = 0;
        this[kClosed] = false;
      }

      get path() {
        return this[kPath];
      }

      get flags() {
        return this[kFlags];
      }

      get mode() {
        return this[kMode];
      }

      get position() {
        return this[kPosition];
      }

      set position(pos) {
        this[kPosition] = pos;
      }

      get closed() {
        return this[kClosed];
      }

      #checkClosed(syscall) {
        if (this[kClosed]) {
          throw createEBADF(syscall);
        }
      }

      async read(buffer, offset, length, position) {
        this.#checkClosed('read');
        throw new ERR_METHOD_NOT_IMPLEMENTED('read');
      }

      readSync(buffer, offset, length, position) {
        this.#checkClosed('read');
        throw new ERR_METHOD_NOT_IMPLEMENTED('readSync');
      }

      async write(buffer, offset, length, position) {
        this.#checkClosed('write');
        throw new ERR_METHOD_NOT_IMPLEMENTED('write');
      }

      writeSync(buffer, offset, length, position) {
        this.#checkClosed('write');
        throw new ERR_METHOD_NOT_IMPLEMENTED('writeSync');
      }

      async readFile(options) {
        this.#checkClosed('read');
        throw new ERR_METHOD_NOT_IMPLEMENTED('readFile');
      }

      readFileSync(options) {
        this.#checkClosed('read');
        throw new ERR_METHOD_NOT_IMPLEMENTED('readFileSync');
      }

      async writeFile(data, options) {
        this.#checkClosed('write');
        throw new ERR_METHOD_NOT_IMPLEMENTED('writeFile');
      }

      writeFileSync(data, options) {
        this.#checkClosed('write');
        throw new ERR_METHOD_NOT_IMPLEMENTED('writeFileSync');
      }

      async stat(options) {
        this.#checkClosed('fstat');
        throw new ERR_METHOD_NOT_IMPLEMENTED('stat');
      }

      statSync(options) {
        this.#checkClosed('fstat');
        throw new ERR_METHOD_NOT_IMPLEMENTED('statSync');
      }

      async truncate(len) {
        this.#checkClosed('ftruncate');
        throw new ERR_METHOD_NOT_IMPLEMENTED('truncate');
      }

      truncateSync(len) {
        this.#checkClosed('ftruncate');
        throw new ERR_METHOD_NOT_IMPLEMENTED('truncateSync');
      }

      chmodSync(mode) {}

      async chmod(mode) {
        this.chmodSync(mode);
      }

      async chown() {}

      utimesSync(atime, mtime) {}

      async utimes(atime, mtime) {
        this.utimesSync(atime, mtime);
      }

      async datasync() {}

      async sync() {}

      async readv(buffers, position) {
        this.#checkClosed('readv');
        let totalRead = 0;
        for (let i = 0; i < buffers.length; i++) {
          const buf = buffers[i];
          const pos = position != null ? position + totalRead : null;
          const { bytesRead } = await this.read(buf, 0, buf.byteLength, pos);
          totalRead += bytesRead;
          if (bytesRead < buf.byteLength) break;
        }
        return { __proto__: null, bytesRead: totalRead, buffers };
      }

      async writev(buffers, position) {
        this.#checkClosed('writev');
        let totalWritten = 0;
        for (let i = 0; i < buffers.length; i++) {
          const buf = buffers[i];
          const pos = position != null ? position + totalWritten : null;
          const { bytesWritten } = await this.write(buf, 0, buf.byteLength, pos);
          totalWritten += bytesWritten;
          if (bytesWritten < buf.byteLength) break;
        }
        return { __proto__: null, bytesWritten: totalWritten, buffers };
      }

      async appendFile(data, options) {
        this.#checkClosed('appendFile');
        const buffer = typeof data === 'string' ?
          Buffer.from(data, options?.encoding) : data;
        await this.write(buffer, 0, buffer.length, null);
      }

      readableWebStream() {
        throw new ERR_METHOD_NOT_IMPLEMENTED('readableWebStream');
      }

      readLines() {
        throw new ERR_METHOD_NOT_IMPLEMENTED('readLines');
      }

      createReadStream() {
        throw new ERR_METHOD_NOT_IMPLEMENTED('createReadStream');
      }

      createWriteStream() {
        throw new ERR_METHOD_NOT_IMPLEMENTED('createWriteStream');
      }

      async close() {
        this[kClosed] = true;
      }

      closeSync() {
        this[kClosed] = true;
      }
    }

    VirtualFileHandle.prototype[SymbolAsyncDispose] = VirtualFileHandle.prototype.close;
    VirtualFileHandle.prototype[SymbolDispose] = VirtualFileHandle.prototype.closeSync;

    class MemoryFileHandle extends VirtualFileHandle {
      #content;
      #size;
      #entry;
      #getStats;

      #checkClosed(syscall) {
        if (this.closed) {
          throw createEBADF(syscall);
        }
      }

      constructor(path, flags, mode, content, entry, getStats) {
        super(path, flags, mode);
        this.#content = content;
        this.#size = content.length;
        this.#entry = entry;
        this.#getStats = getStats;

        if (this[kAccess].truncate) {
          this.#content = Buffer.alloc(0);
          this.#size = 0;
          if (entry) {
            entry.content = this.#content;
          }
        }
      }

      #checkWritable() {
        if (!this[kAccess].writable) {
          throw createEBADF('write');
        }
      }

      #checkReadable() {
        if (!this[kAccess].readable) {
          throw createEBADF('read');
        }
      }

      #isAppend() {
        return this[kAccess].append;
      }

      get content() {

        if (this.#entry?.isDynamic && this.#entry.isDynamic()) {
          return this.#entry.getContentSync();
        }
        return this.#content.subarray(0, this.#size);
      }

      async getContentAsync() {

        if (this.#entry?.getContentAsync) {
          return this.#entry.getContentAsync();
        }
        return this.#content;
      }

      readSync(buffer, offset, length, position) {
        this.#checkClosed('read');
        this.#checkReadable();

        const content = this.content;
        const useCurrentPosition = isCurrentPosition(position);
        const readPos = useCurrentPosition ? this.position : Number(position);
        const available = content.length - readPos;

        if (available <= 0) {
          return 0;
        }

        const bytesToRead = MathMin(length, available);
        content.copy(buffer, offset, readPos, readPos + bytesToRead);

        if (useCurrentPosition) {
          this.position = readPos + bytesToRead;
        }

        return bytesToRead;
      }

      async read(buffer, offset, length, position) {
        const bytesRead = this.readSync(buffer, offset, length, position);
        return { __proto__: null, bytesRead, buffer };
      }

      writeSync(buffer, offset, length, position) {
        this.#checkClosed('write');
        this.#checkWritable();

        const useCurrentPosition = isCurrentPosition(position);
        const writePos = this.#isAppend() ?
          this.#size :
          (useCurrentPosition ? this.position : Number(position));
        const data = buffer.subarray(offset, offset + length);

        const neededSize = writePos + length;
        if (neededSize > this.#content.length) {
          const newCapacity = MathMax(neededSize, this.#content.length * 2);
          const newContent = Buffer.alloc(newCapacity);
          this.#content.copy(newContent, 0, 0, this.#size);
          this.#content = newContent;
        }

        data.copy(this.#content, writePos);

        if (neededSize > this.#size) {
          this.#size = neededSize;
        }

        if (this.#entry) {
          const now = DateNow();
          this.#entry.content = this.#content.subarray(0, this.#size);
          this.#entry.mtime = now;
          this.#entry.ctime = now;
        }

        if (useCurrentPosition) {
          this.position = writePos + length;
        }

        return length;
      }

      async write(buffer, offset, length, position) {
        const bytesWritten = this.writeSync(buffer, offset, length, position);
        return { __proto__: null, bytesWritten, buffer };
      }

      readFileSync(options) {
        this.#checkClosed('read');
        this.#checkReadable();

        const content = this.content;
        const encoding = typeof options === 'string' ? options : options?.encoding;
        if (encoding) {
          return content.toString(encoding);
        }
        return Buffer.from(content);
      }

      async readFile(options) {
        this.#checkClosed('read');
        this.#checkReadable();

        const content = await this.getContentAsync();
        const encoding = typeof options === 'string' ? options : options?.encoding;
        if (encoding) {
          return content.toString(encoding);
        }
        return Buffer.from(content);
      }

      writeFileSync(data, options) {
        const buffer = typeof data === 'string' ? Buffer.from(data, options?.encoding) : data;
        this.writeSync(buffer, 0, buffer.length, null);
      }

      async writeFile(data, options) {
        this.writeFileSync(data, options);
      }

      statSync(options) {
        this.#checkClosed('fstat');
        if (this.#getStats) {
          return this.#getStats(this.#size);
        }
        throw new ERR_INVALID_STATE('stats not available');
      }

      chmodSync(mode) {
        this.#checkClosed('fchmod');
        mode = parseFileMode(mode, 'mode');
        if (this.#entry) {
          this.#entry.mode = (this.#entry.mode & ~0o7777) | (mode & 0o7777);
          this.#entry.ctime = DateNow();
        }
      }

      utimesSync(atime, mtime) {
        this.#checkClosed('futimes');
        const atimeMs = toUnixTimestamp(atime, 'atime') * 1000;
        const mtimeMs = toUnixTimestamp(mtime, 'mtime') * 1000;
        if (this.#entry) {
          this.#entry.atime = atimeMs;
          this.#entry.mtime = mtimeMs;
          this.#entry.ctime = DateNow();
        }
      }

      async stat(options) {
        return this.statSync(options);
      }

      truncateSync(len = 0) {
        this.#checkClosed('ftruncate');
        this.#checkWritable();

        if (len < this.#size) {

          this.#content.fill(0, len, this.#size);
          this.#size = len;
        } else if (len > this.#size) {
          if (len > this.#content.length) {
            const newContent = Buffer.alloc(len);
            this.#content.copy(newContent, 0, 0, this.#size);
            this.#content = newContent;
          } else {

            this.#content.fill(0, this.#size, len);
          }
          this.#size = len;
        }

        if (this.#entry) {
          const now = DateNow();
          this.#entry.content = this.#content.subarray(0, this.#size);
          this.#entry.mtime = now;
          this.#entry.ctime = now;
        }
      }

      async truncate(len) {
        this.truncateSync(len);
      }
    }

    module.exports = {
      VirtualFileHandle,
      MemoryFileHandle,
      decodeOpenFlags,
      kAccess,
    };
  },

  "internal/vfs/fd": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeBind,
      ObjectDefineProperty,
      SafeMap,
      Symbol,
    } = primordials;

    const kFd = Symbol('kFd');
    const kEntry = Symbol('kEntry');

    const VFS_FD_MASK = 0x40000000;
    let nextFd = 0;

    const openFDs = new SafeMap();

    class VirtualFD {

      constructor(fd, entry) {
        this[kFd] = fd;
        this[kEntry] = entry;
      }

      get fd() {
        return this[kFd];
      }

      get entry() {
        return this[kEntry];
      }

      getAsyncId() {
        return this[kFd];
      }

      async close() {
        await this[kEntry].close();
        closeVirtualFd(this[kFd]);
      }

      closeSync() {
        this[kEntry].closeSync();
        closeVirtualFd(this[kFd]);
      }
    }

    const vfsFileHandleMethods = [
      'appendFile', 'chmod', 'chown', 'datasync', 'sync', 'read', 'readv',
      'readFile', 'stat', 'truncate', 'utimes', 'write', 'writev', 'writeFile',
    ];
    let FileHandle;

    function createVfsFileHandle(vfd) {
      FileHandle ??= require('internal/fs/promises').FileHandle;
      const fileHandle = new FileHandle(vfd);
      const entry = vfd.entry;
      for (let i = 0; i < vfsFileHandleMethods.length; i++) {
        const method = vfsFileHandleMethods[i];
        ObjectDefineProperty(fileHandle, method, {
          __proto__: null,
          configurable: true,
          value: FunctionPrototypeBind(entry[method], entry),
          writable: true,
        });
      }
      return fileHandle;
    }

    function openVirtualFd(entry) {
      const fd = VFS_FD_MASK | nextFd++;
      const vfd = new VirtualFD(fd, entry);
      openFDs.set(fd, vfd);
      return fd;
    }

    function getVirtualFd(fd) {
      return openFDs.get(fd);
    }

    function closeVirtualFd(fd) {
      return openFDs.delete(fd);
    }

    module.exports = {
      VFS_FD_MASK,
      VirtualFD,
      createVfsFileHandle,
      openVirtualFd,
      getVirtualFd,
      closeVirtualFd,
    };
  },

  "internal/vfs/dir": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      SymbolAsyncDispose,
      SymbolAsyncIterator,
      SymbolDispose,
    } = primordials;

    const {
      codes: {
        ERR_DIR_CLOSED,
      },
    } = require('internal/errors');

    class VirtualDir {
      #path;
      #entries;
      #index;
      #closed;

      constructor(dirPath, entries) {
        this.#path = dirPath;
        this.#entries = entries;
        this.#index = 0;
        this.#closed = false;
      }

      get path() {
        return this.#path;
      }

      readSync() {
        if (this.#closed) {
          throw new ERR_DIR_CLOSED();
        }
        if (this.#index >= this.#entries.length) {
          return null;
        }
        return this.#entries[this.#index++];
      }

      async read(callback) {
        if (typeof callback === 'function') {
          try {
            const result = this.readSync();
            process.nextTick(callback, null, result);
          } catch (err) {
            process.nextTick(callback, err);
          }
          return;
        }
        return this.readSync();
      }

      closeSync() {
        if (this.#closed) {
          throw new ERR_DIR_CLOSED();
        }
        this.#closed = true;
      }

      async close(callback) {
        if (typeof callback === 'function') {
          this.closeSync();
          process.nextTick(callback, null);
          return;
        }
        this.closeSync();
      }

      async *entries() {
        if (this.#closed) {
          throw new ERR_DIR_CLOSED();
        }
        try {
          let entry;
          while ((entry = this.readSync()) !== null) {
            yield entry;
          }
        } finally {
          if (!this.#closed) {
            this.closeSync();
          }
        }
      }

      [SymbolDispose]() {
        if (!this.#closed) {
          this.closeSync();
        }
      }

      async [SymbolAsyncDispose]() {
        if (!this.#closed) {
          this.closeSync();
        }
      }
    }

    VirtualDir.prototype[SymbolAsyncIterator] = VirtualDir.prototype.entries;

    module.exports = {
      VirtualDir,
    };
  },

  "internal/vfs/streams": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      MathMin,
    } = primordials;

    const { Buffer } = require('buffer');
    const { Readable, Writable } = require('stream');
    const { createEBADF } = require('internal/vfs/errors');
    const { getVirtualFd } = require('internal/vfs/fd');
    const { kEmptyObject } = require('internal/util');
    const { validateInteger } = require('internal/validators');
    const {
      codes: {
        ERR_OUT_OF_RANGE,
      },
    } = require('internal/errors');

    class VirtualReadStream extends Readable {
      #vfs;
      #path;
      #fd = null;
      #end;
      #pos;
      #content = null;
      #autoClose;

      bytesRead = 0;

      pending = true;

      constructor(vfs, filePath, options = kEmptyObject) {
        const {
          start,
          end,
          highWaterMark = 64 * 1024,
          encoding,
          fd,
          ...streamOptions
        } = options;

        if (start !== undefined) {
          validateInteger(start, 'start', 0);
        }
        if (end !== undefined && end !== Infinity) {
          validateInteger(end, 'end', 0);
        }
        if (start !== undefined && end !== undefined && end !== Infinity &&
            start > end) {
          throw new ERR_OUT_OF_RANGE(
            'start',
            `<= "end" (here: ${end})`,
            start,
          );
        }

        super({ ...streamOptions, highWaterMark, encoding });

        this.#vfs = vfs;
        this.#path = filePath;
        this.#end = end === undefined ? Infinity : end;
        this.#pos = start === undefined ? 0 : start;
        this.#autoClose = options.autoClose !== false;

        if (fd !== null && fd !== undefined) {
          this.#fd = fd;
        }
      }

      get path() {
        return this.#path;
      }

      _construct(callback) {
        try {
          if (this.#fd === null) {
            this.#fd = this.#vfs.openSync(this.#path);
          }
          callback();
          this.emit('open', this.#fd);
          this.emit('ready');
        } catch (err) {
          callback(err);
        }
      }

      _read(size) {
        if (this.destroyed || this.#fd === null) {
          this.destroy(createEBADF('read'));
          return;
        }

        if (this.#content === null) {
          try {
            const vfd = getVirtualFd(this.#fd);
            if (!vfd) {
              this.destroy(createEBADF('read'));
              return;
            }

            this.#content = vfd.entry.readFileSync();
            this.pending = false;
          } catch (err) {
            this.destroy(err);
            return;
          }
        }

        const endPos = this.#end === Infinity ? this.#content.length : this.#end + 1;
        const remaining = MathMin(endPos, this.#content.length) - this.#pos;
        if (remaining <= 0) {
          this.push(null);
          return;
        }

        const bytesToRead = MathMin(size, remaining);
        const chunk = this.#content.subarray(this.#pos, this.#pos + bytesToRead);
        this.#pos += bytesToRead;
        this.bytesRead += bytesToRead;

        this.push(chunk);

        if (this.#pos >= endPos || this.#pos >= this.#content.length) {
          this.push(null);
        }
      }

      #close() {
        if (this.#fd !== null) {
          try {
            this.#vfs.closeSync(this.#fd);
          } catch {

          }
          this.#fd = null;
        }
      }

      _destroy(err, callback) {
        if (this.#autoClose) {
          this.#close();
        }
        callback(err);
      }
    }

    class VirtualWriteStream extends Writable {
      #vfs;
      #path;
      #fd = null;
      #autoClose;
      #start;

      bytesWritten = 0;

      pending = true;

      constructor(vfs, filePath, options = kEmptyObject) {
        const {
          highWaterMark = 64 * 1024,
          ...streamOptions
        } = options;

        if (options.start !== undefined) {
          validateInteger(options.start, 'start', 0);
        }

        super({ ...streamOptions, highWaterMark });

        this.#vfs = vfs;
        this.#path = filePath;
        this.#autoClose = options.autoClose !== false;
        this.#start = options.start;

        const fd = options.fd;
        if (fd !== null && fd !== undefined) {

          this.#fd = fd;
          if (this.#start !== undefined) {
            this.#setPosition(this.#start);
          }
          process.nextTick(() => {
            this.emit('open', this.#fd);
            this.emit('ready');
          });
        } else {

          const flags = options.flags || 'w';
          try {
            this.#fd = this.#vfs.openSync(this.#path, flags);
            if (this.#start !== undefined) {
              this.#setPosition(this.#start);
            }
          } catch (err) {
            process.nextTick(() => this.destroy(err));
            return;
          }
          process.nextTick(() => {
            this.emit('open', this.#fd);
            this.emit('ready');
          });
        }
      }

      #setPosition(pos) {
        const vfd = getVirtualFd(this.#fd);
        if (vfd) {
          vfd.entry.position = pos;
        }
      }

      get path() {
        return this.#path;
      }

      _write(chunk, encoding, callback) {
        if (this.destroyed || this.#fd === null) {
          callback(createEBADF('write'));
          return;
        }

        try {
          const buffer = typeof chunk === 'string' ?
            Buffer.from(chunk, encoding) : chunk;
          this.#vfs.writeSync(this.#fd, buffer, 0, buffer.length, null);
          this.bytesWritten += buffer.length;
          this.pending = false;
          callback();
        } catch (err) {
          callback(err);
        }
      }

      _final(callback) {
        callback();
      }

      #close() {
        if (this.#fd !== null) {
          try {
            this.#vfs.closeSync(this.#fd);
          } catch {

          }
          this.#fd = null;
        }
      }

      _destroy(err, callback) {
        if (this.#autoClose) {
          this.#close();
        }
        callback(err);
      }
    }

    module.exports = {
      VirtualReadStream,
      VirtualWriteStream,
    };
  },

  "internal/vfs/watcher": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      ObjectAssign,
      Promise,
      PromiseResolve,
      SafeMap,
      SafeSet,
      SymbolAsyncIterator,
    } = primordials;

    const { AbortError } = require('internal/errors');
    const { Buffer } = require('buffer');
    const { EventEmitter } = require('events');
    const { basename, join } = require('path');
    const {
      setInterval,
      clearInterval,
    } = require('timers');
    const { kEmptyObject } = require('internal/util');

    class VFSWatcher extends EventEmitter {
      #vfs;
      #path;
      #interval;
      #timer = null;
      #lastStats;
      #closed = false;
      #persistent;
      #recursive;
      #encoding;
      #trackedFiles;
      #signal;
      #abortHandler = null;

      constructor(provider, path, options = kEmptyObject) {
        super();

        this.#vfs = provider;
        this.#path = path;
        this.#interval = options.interval ?? 100;
        this.#persistent = options.persistent !== false;
        this.#recursive = options.recursive === true;
        this.#encoding = options.encoding;
        this.#trackedFiles = new SafeMap();
        this.#signal = options.signal;

        if (this.#signal) {
          if (this.#signal.aborted) {
            this.close();
            return;
          }
          this.#abortHandler = () => this.close();
          this.#signal.addEventListener('abort', this.#abortHandler, { once: true });
        }

        this.#lastStats = this.#getStats();

        if (this.#lastStats?.isDirectory()) {
          if (this.#recursive) {
            this.#buildFileList(this.#path, '');
          } else {
            this.#buildChildList(this.#path);
          }
        }

        this.#startPolling();
      }

      #encodeFilename(filename) {
        if (this.#encoding === 'buffer') {
          return Buffer.from(filename);
        }
        return filename;
      }

      #getStats() {
        try {
          return this.#vfs.statSync(this.#path);
        } catch {
          return null;
        }
      }

      #startPolling() {
        if (this.#closed) return;

        this.#timer = setInterval(() => this.#poll(), this.#interval);

        if (!this.#persistent && this.#timer.unref) {
          this.#timer.unref();
        }
      }

      #poll() {
        if (this.#closed) return;

        if (this.#lastStats?.isDirectory()) {
          this.#pollDirectory();
          return;
        }

        const newStats = this.#getStats();

        if (this.#statsChanged(this.#lastStats, newStats)) {
          const eventType = this.#determineEventType(this.#lastStats, newStats);
          const filename = this.#encodeFilename(basename(this.#path));
          this.emit('change', eventType, filename);
        }

        this.#lastStats = newStats;
      }

      #pollDirectory() {

        if (this.#recursive) {
          this.#rescanRecursive(this.#path, '');
        } else {
          this.#rescanChildren(this.#path);
        }

        for (const { 0: filePath, 1: info } of this.#trackedFiles) {
          const newStats = this.#getStatsFor(filePath);
          if (newStats === null && info.stats !== null) {

            this.emit('change', 'rename', this.#encodeFilename(info.relativePath));
            this.#trackedFiles.delete(filePath);
          } else if (this.#statsChanged(info.stats, newStats)) {
            const eventType = this.#determineEventType(info.stats, newStats);
            this.emit('change', eventType, this.#encodeFilename(info.relativePath));
            info.stats = newStats;
          }
        }
      }

      #rescanChildren(dirPath) {
        try {
          const entries = this.#vfs.readdirSync(dirPath);
          for (const name of entries) {
            const fullPath = join(dirPath, name);
            if (!this.#trackedFiles.has(fullPath)) {
              const stats = this.#getStatsFor(fullPath);
              this.#trackedFiles.set(fullPath, {
                stats,
                relativePath: name,
              });
              this.emit('change', 'rename', this.#encodeFilename(name));
            }
          }
        } catch {

        }
      }

      #rescanRecursive(dirPath, relativePath) {
        try {
          const entries = this.#vfs.readdirSync(dirPath, { withFileTypes: true });
          for (const entry of entries) {
            const fullPath = join(dirPath, entry.name);
            const relPath = relativePath ?
              join(relativePath, entry.name) : entry.name;

            if (entry.isDirectory()) {
              this.#rescanRecursive(fullPath, relPath);
            } else if (!this.#trackedFiles.has(fullPath)) {
              const stats = this.#getStatsFor(fullPath);
              this.#trackedFiles.set(fullPath, {
                stats,
                relativePath: relPath,
              });
              this.emit('change', 'rename', this.#encodeFilename(relPath));
            }
          }
        } catch {

        }
      }

      #getStatsFor(filePath) {
        try {
          return this.#vfs.statSync(filePath);
        } catch {
          return null;
        }
      }

      #buildFileList(dirPath, relativePath) {
        try {
          const entries = this.#vfs.readdirSync(dirPath, { withFileTypes: true });
          for (const entry of entries) {
            const fullPath = join(dirPath, entry.name);
            const relPath = relativePath ? join(relativePath, entry.name) : entry.name;

            if (entry.isDirectory()) {

              this.#buildFileList(fullPath, relPath);
            } else {

              const stats = this.#getStatsFor(fullPath);
              this.#trackedFiles.set(fullPath, {
                stats,
                relativePath: relPath,
              });
            }
          }
        } catch {

        }
      }

      #buildChildList(dirPath) {
        try {
          const entries = this.#vfs.readdirSync(dirPath);
          for (const name of entries) {
            const fullPath = join(dirPath, name);
            const stats = this.#getStatsFor(fullPath);
            this.#trackedFiles.set(fullPath, {
              stats,
              relativePath: name,
            });
          }
        } catch {

        }
      }

      #statsChanged(oldStats, newStats) {

        if ((oldStats === null) !== (newStats === null)) {
          return true;
        }

        if (oldStats === null && newStats === null) {
          return false;
        }

        if (oldStats.mtimeMs !== newStats.mtimeMs) {
          return true;
        }
        if (oldStats.size !== newStats.size) {
          return true;
        }

        return false;
      }

      #determineEventType(oldStats, newStats) {

        if ((oldStats === null) !== (newStats === null)) {
          return 'rename';
        }

        return 'change';
      }

      close() {
        if (this.#closed) return;
        this.#closed = true;

        if (this.#timer) {
          clearInterval(this.#timer);
          this.#timer = null;
        }

        this.#trackedFiles.clear();

        if (this.#signal && this.#abortHandler) {
          this.#signal.removeEventListener('abort', this.#abortHandler);
        }

        this.emit('close');
      }

      unref() {
        this.#timer?.unref?.();
        return this;
      }

      ref() {
        this.#timer?.ref?.();
        return this;
      }
    }

    class VFSStatWatcher extends EventEmitter {
      #vfs;
      #path;
      #interval;
      #persistent;
      #bigint;
      #closed = false;
      #timer = null;
      #lastStats;
      #listeners;

      constructor(provider, path, options = kEmptyObject) {
        super();

        this.#vfs = provider;
        this.#path = path;
        this.#interval = options.interval ?? 5007;
        this.#persistent = options.persistent !== false;
        this.#bigint = options.bigint === true;
        this.#listeners = new SafeSet();

        this.#lastStats = this.#getStats();

        this.#startPolling();
      }

      #getStats() {
        try {
          return this.#vfs.statSync(this.#path, { bigint: this.#bigint });
        } catch {

          return this.#createZeroStats();
        }
      }

      #createZeroStats() {
        const { createZeroStats } = require('internal/vfs/stats');
        return createZeroStats({ bigint: this.#bigint });
      }

      #startPolling() {
        if (this.#closed) return;

        this.#timer = setInterval(() => this.#poll(), this.#interval);

        if (!this.#persistent && this.#timer.unref) {
          this.#timer.unref();
        }
      }

      #poll() {
        if (this.#closed) return;

        const newStats = this.#getStats();

        if (this.#statsChanged(this.#lastStats, newStats)) {
          const prevStats = this.#lastStats;
          this.#lastStats = newStats;
          this.emit('change', newStats, prevStats);
        }
      }

      #statsChanged(oldStats, newStats) {

        if (oldStats.mtimeMs !== newStats.mtimeMs) {
          return true;
        }
        if (oldStats.ctimeMs !== newStats.ctimeMs) {
          return true;
        }
        if (oldStats.size !== newStats.size) {
          return true;
        }
        return false;
      }

      addListener(event, listener) {
        if (event === 'change') {
          this.#listeners.add(listener);
        }
        super.addListener(event, listener);
        return this;
      }

      removeListener(event, listener) {
        if (event === 'change') {
          this.#listeners.delete(listener);
        }
        super.removeListener(event, listener);
        return this;
      }

      removeAllListeners(eventName) {
        if (eventName === 'change') {
          this.#listeners.clear();
        }
        super.removeAllListeners(eventName);
        return this;
      }

      hasNoListeners() {
        return this.#listeners.size === 0;
      }

      stop() {
        if (this.#closed) return;
        this.#closed = true;

        if (this.#timer) {
          clearInterval(this.#timer);
          this.#timer = null;
        }

        this.emit('stop');
      }

      unref() {
        this.#timer?.unref?.();
        return this;
      }

      ref() {
        this.#timer?.ref?.();
        return this;
      }
    }

    const kMaxPendingEvents = 1024;

    class VFSWatchAsyncIterable {
      #watcher;
      #closed = false;
      #pendingEvents = [];
      #pendingResolvers = [];

      constructor(provider, path, options = kEmptyObject) {

        const signal = options.signal;
        const watcherOptions = ObjectAssign({ __proto__: null }, options);
        delete watcherOptions.signal;
        this.#watcher = new VFSWatcher(provider, path, watcherOptions);

        this.#watcher.on('change', (eventType, filename) => {
          const event = { eventType, filename };
          if (this.#pendingResolvers.length > 0) {
            const { resolve } = this.#pendingResolvers.shift();
            resolve({ done: false, value: event });
          } else if (this.#pendingEvents.length < kMaxPendingEvents) {
            ArrayPrototypePush(this.#pendingEvents, event);
          }

        });

        this.#watcher.on('close', () => {
          this.#closed = true;

          while (this.#pendingResolvers.length > 0) {
            const { resolve } = this.#pendingResolvers.shift();
            resolve({ done: true, value: undefined });
          }
        });

        if (signal) {
          const onAbort = () => {
            this.#closed = true;
            const err = new AbortError(undefined, { cause: signal.reason });
            while (this.#pendingResolvers.length > 0) {
              const { reject } = this.#pendingResolvers.shift();
              reject(err);
            }
            this.#watcher.close();
          };
          if (signal.aborted) {
            onAbort();
          } else {
            signal.addEventListener('abort', onAbort, { once: true });
          }
        }
      }

      [SymbolAsyncIterator]() {
        return this;
      }

      next() {
        if (this.#closed) {
          return PromiseResolve({ done: true, value: undefined });
        }

        if (this.#pendingEvents.length > 0) {
          const event = this.#pendingEvents.shift();
          return PromiseResolve({ done: false, value: event });
        }

        return new Promise((resolve, reject) => {
          ArrayPrototypePush(this.#pendingResolvers, { resolve, reject });
        });
      }

      return() {
        this.#watcher.close();
        return PromiseResolve({ done: true, value: undefined });
      }

      throw(error) {
        this.#watcher.close();
        return PromiseResolve({ done: true, value: undefined });
      }
    }

    module.exports = {
      VFSWatcher,
      VFSStatWatcher,
      VFSWatchAsyncIterable,
    };
  },

  "internal/vfs/root": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      ArrayPrototypeSort,
      String,
      StringPrototypeIndexOf,
      StringPrototypeSlice,
    } = primordials;

    const { Dirent } = require('internal/fs/utils');
    const { VirtualProvider } = require('internal/vfs/provider');
    const { decodeOpenFlags } = require('internal/vfs/file_handle');
    const {
      createEEXIST,
      createEINVAL,
      createEISDIR,
      createENOENT,
      createEROFS,
    } = require('internal/vfs/errors');
    const { createDirectoryStats } = require('internal/vfs/stats');
    const { isLayerId } = require('internal/vfs/router');
    const {
      fs: {
        UV_DIRENT_DIR,
      },
    } = internalBinding('constants');

    const kRoot = 0;
    const kLayer = 1;

    class ReservedRootProvider extends VirtualProvider {
      #layers;

      constructor(layers) {
        super();
        this.#layers = layers;
      }

      get readonly() { return true; }

      #lookup(path, syscall) {
        if (path === '/') return { __proto__: null, kind: kRoot };
        if (StringPrototypeIndexOf(path, '/', 1) === -1) {
          const segment = StringPrototypeSlice(path, 1);
          if (isLayerId(segment)) {
            const layerId = +segment;
            if (this.#layers.has(layerId)) {
              return { __proto__: null, kind: kLayer, layerId };
            }
          }
        }
        throw createENOENT(syscall, path);
      }

      #directoryStats(options) {
        return createDirectoryStats({ __proto__: null, mode: 0o555, bigint: options?.bigint });
      }

      openSync(path, flags, mode) {
        const { writable, create } = decodeOpenFlags(flags ?? 'r');
        if (writable || create) throw createEROFS('open', path);
        this.#lookup(path, 'open');

        throw createEISDIR('open', path);
      }

      async open(path, flags, mode) {
        return this.openSync(path, flags, mode);
      }

      statSync(path, options) {
        this.#lookup(path, 'stat');
        return this.#directoryStats(options);
      }

      async stat(path, options) {
        return this.statSync(path, options);
      }

      readdirSync(path, options) {
        const entry = this.#lookup(path, 'scandir');
        if (entry.kind !== kRoot) {

          throw createENOENT('scandir', path);
        }
        const withFileTypes = options?.withFileTypes === true;
        const recursive = options?.recursive === true;

        const layerIds = [];
        for (const layerId of this.#layers.keys()) {
          ArrayPrototypePush(layerIds, layerId);
        }
        ArrayPrototypeSort(layerIds, (a, b) => a - b);

        const result = [];
        for (let i = 0; i < layerIds.length; i++) {
          const name = String(layerIds[i]);
          ArrayPrototypePush(result, withFileTypes ?
            new Dirent(name, UV_DIRENT_DIR, '/') : name);
        }

        if (recursive) {
          const layerOptions = { __proto__: null, withFileTypes, recursive: true };
          for (let i = 0; i < layerIds.length; i++) {
            const prefix = `${layerIds[i]}/`;
            const provider = this.#layers.get(layerIds[i]).provider;
            const entries = provider.readdirSync('/', layerOptions);
            for (let j = 0; j < entries.length; j++) {
              if (withFileTypes) {
                entries[j].name = prefix + entries[j].name;
                ArrayPrototypePush(result, entries[j]);
              } else {
                ArrayPrototypePush(result, prefix + entries[j]);
              }
            }
          }
        }
        return result;
      }

      async readdir(path, options) {
        return this.readdirSync(path, options);
      }

      readlinkSync(path, options) {
        this.#lookup(path, 'readlink');

        throw createEINVAL('readlink', path);
      }

      async readlink(path, options) {
        return this.readlinkSync(path, options);
      }

      realpathSync(path, options) {
        this.#lookup(path, 'realpath');
        return path;
      }

      async realpath(path, options) {
        return this.realpathSync(path, options);
      }

      mkdirSync(path, options) {

        try {
          this.#lookup(path, 'mkdir');
        } catch {
          throw createEROFS('mkdir', path);
        }
        if (options?.recursive === true) return undefined;
        throw createEEXIST('mkdir', path);
      }

      async mkdir(path, options) {
        return this.mkdirSync(path, options);
      }

      rmdirSync(path) {
        this.#lookup(path, 'rmdir');
        throw createEROFS('rmdir', path);
      }

      unlinkSync(path) {
        this.#lookup(path, 'unlink');
        throw createEROFS('unlink', path);
      }

      chmodSync(path, mode) {
        this.#lookup(path, 'chmod');
        throw createEROFS('chmod', path);
      }

      lchmodSync(path, mode) {
        this.chmodSync(path, mode);
      }

      chownSync(path, uid, gid) {
        this.#lookup(path, 'chown');
        throw createEROFS('chown', path);
      }

      utimesSync(path, atime, mtime) {
        this.#lookup(path, 'utime');
        throw createEROFS('utime', path);
      }

      lutimesSync(path, atime, mtime) {
        this.utimesSync(path, atime, mtime);
      }
    }

    module.exports = {
      ReservedRootProvider,
    };
  },

  "internal/vfs/providers/memory": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayFrom,
      ArrayPrototypePop,
      ArrayPrototypePush,
      DateNow,
      SafeMap,
      SafeSet,
      StringPrototypeReplaceAll,
      StringPrototypeStartsWith,
      Symbol,
    } = primordials;

    const { Buffer } = require('buffer');
    const { isPromise } = require('util/types');
    const { posix: pathPosix } = require('path');
    const { VirtualProvider } = require('internal/vfs/provider');
    const { MemoryFileHandle, decodeOpenFlags } = require('internal/vfs/file_handle');
    const {
      VFSWatcher,
      VFSStatWatcher,
      VFSWatchAsyncIterable,
    } = require('internal/vfs/watcher');
    const {
      codes: {
        ERR_INVALID_STATE,
      },
    } = require('internal/errors');
    const {
      createENOENT,
      createENOTDIR,
      createENOTEMPTY,
      createEISDIR,
      createEEXIST,
      createEINVAL,
      createELOOP,
      createEROFS,
    } = require('internal/vfs/errors');
    const {
      createFileStats,
      createDirectoryStats,
      createSymlinkStats,
    } = require('internal/vfs/stats');
    const { Dirent } = require('internal/fs/utils');
    const { kEmptyObject } = require('internal/util');
    const {
      fs: {
        UV_DIRENT_FILE,
        UV_DIRENT_DIR,
        UV_DIRENT_LINK,
      },
    } = internalBinding('constants');

    function toMs(time) {
      if (typeof time === 'number') return time * 1000;
      if (typeof time === 'string') return DateNow();
      if (typeof time === 'object' && time !== null) return +time;
      return time;
    }

    const kRoot = Symbol('kRoot');
    const kReadonly = Symbol('kReadonly');
    const kStatWatchers = Symbol('kStatWatchers');

    const TYPE_FILE = 0;
    const TYPE_DIR = 1;
    const TYPE_SYMLINK = 2;

    const kMaxSymlinkDepth = 40;

    class MemoryEntry {
      constructor(type, options = kEmptyObject) {
        this.type = type;
        this.mode = options.mode ?? (type === TYPE_DIR ? 0o755 : 0o644);
        this.content = null;
        this.contentProvider = null;
        this.target = null;
        this.children = null;
        this.populate = null;
        this.populated = true;
        this.nlink = 1;
        this.uid = 0;
        this.gid = 0;
        const now = DateNow();
        this.atime = now;
        this.mtime = now;
        this.ctime = now;
        this.birthtime = now;
      }

      getContentSync() {
        if (this.contentProvider !== null) {
          const result = this.contentProvider();
          if (isPromise(result)) {

            throw new ERR_INVALID_STATE('cannot use sync API with async content provider');
          }
          return typeof result === 'string' ? Buffer.from(result) : result;
        }
        return this.content;
      }

      async getContentAsync() {
        if (this.contentProvider !== null) {
          const result = await this.contentProvider();
          return typeof result === 'string' ? Buffer.from(result) : result;
        }
        return this.content;
      }

      isDynamic() {
        return this.contentProvider !== null;
      }

      isFile() {
        return this.type === TYPE_FILE;
      }

      isDirectory() {
        return this.type === TYPE_DIR;
      }

      isSymbolicLink() {
        return this.type === TYPE_SYMLINK;
      }
    }

    class MemoryProvider extends VirtualProvider {
      constructor() {
        super();

        this[kRoot] = new MemoryEntry(TYPE_DIR);
        this[kRoot].children = new SafeMap();
        this[kReadonly] = false;

        this[kStatWatchers] = new SafeMap();
      }

      get readonly() {
        return this[kReadonly];
      }

      get supportsWatch() {
        return true;
      }

      setReadOnly() {
        this[kReadonly] = true;
      }

      get supportsSymlinks() {
        return true;
      }

      #normalizePath(path) {

        let normalized = StringPrototypeReplaceAll(path, '\\', '/');

        if (normalized[0] !== '/') {
          normalized = '/' + normalized;
        }

        return pathPosix.normalize(normalized);
      }

      #splitPath(path) {
        if (path === '/') {
          return [];
        }
        return path.slice(1).split('/');
      }

      #resolveSymlinkTarget(symlinkPath, target) {
        if (target.startsWith('/')) {
          return this.#normalizePath(target);
        }

        const parentPath = pathPosix.dirname(symlinkPath);
        return this.#normalizePath(pathPosix.join(parentPath, target));
      }

      #lookupEntry(path, followSymlinks = true, depth = 0) {
        const normalized = this.#normalizePath(path);

        if (normalized === '/') {
          return { entry: this[kRoot], resolvedPath: '/' };
        }

        const segments = this.#splitPath(normalized);
        let current = this[kRoot];
        let currentPath = '/';

        for (let i = 0; i < segments.length; i++) {
          const segment = segments[i];

          if (current.isSymbolicLink()) {
            if (depth >= kMaxSymlinkDepth) {
              return { entry: null, resolvedPath: null, eloop: true };
            }
            const targetPath = this.#resolveSymlinkTarget(currentPath, current.target);
            const result = this.#lookupEntry(targetPath, true, depth + 1);
            if (result.eloop) {
              return result;
            }
            if (!result.entry) {
              return { entry: null, resolvedPath: null };
            }
            current = result.entry;
            currentPath = result.resolvedPath;
          }

          if (!current.isDirectory()) {
            return { entry: null, resolvedPath: null };
          }

          this.#ensurePopulated(current, currentPath);

          const entry = current.children.get(segment);
          if (!entry) {
            return { entry: null, resolvedPath: null };
          }

          currentPath = pathPosix.join(currentPath, segment);
          current = entry;
        }

        if (current.isSymbolicLink() && followSymlinks) {
          if (depth >= kMaxSymlinkDepth) {
            return { entry: null, resolvedPath: null, eloop: true };
          }
          const targetPath = this.#resolveSymlinkTarget(currentPath, current.target);
          return this.#lookupEntry(targetPath, true, depth + 1);
        }

        return { entry: current, resolvedPath: currentPath };
      }

      #getEntry(path, syscall, followSymlinks = true) {
        const result = this.#lookupEntry(path, followSymlinks);
        if (result.eloop) {
          throw createELOOP(syscall, path);
        }
        if (!result.entry) {
          throw createENOENT(syscall, path);
        }
        return result.entry;
      }

      #ensureParent(path, create, syscall) {
        if (path === '/') {
          return this[kRoot];
        }
        const parentPath = pathPosix.dirname(path);

        const segments = this.#splitPath(parentPath);
        let current = this[kRoot];

        for (let i = 0; i < segments.length; i++) {
          const segment = segments[i];
          const currentPath = pathPosix.join('/', ...segments.slice(0, i));

          if (current.isSymbolicLink()) {
            const targetPath = this.#resolveSymlinkTarget(currentPath, current.target);
            const result = this.#lookupEntry(targetPath, true, 0);
            if (!result.entry) {
              throw createENOENT(syscall, path);
            }
            current = result.entry;
          }

          if (!current.isDirectory()) {
            throw createENOTDIR(syscall, path);
          }

          this.#ensurePopulated(current, currentPath);

          let entry = current.children.get(segment);
          if (!entry) {
            if (create) {
              entry = new MemoryEntry(TYPE_DIR);
              entry.children = new SafeMap();
              current.children.set(segment, entry);
            } else {
              throw createENOENT(syscall, path);
            }
          }
          current = entry;
        }

        if (current.isSymbolicLink()) {
          const targetPath = this.#resolveSymlinkTarget(parentPath, current.target);
          const result = this.#lookupEntry(targetPath, true, 0);
          if (!result.entry) {
            throw createENOENT(syscall, path);
          }
          current = result.entry;
        }

        if (!current.isDirectory()) {
          throw createENOTDIR(syscall, path);
        }

        this.#ensurePopulated(current, parentPath);

        return current;
      }

      #createStats(entry, size, bigint) {
        const options = {
          mode: entry.mode,
          nlink: entry.nlink,
          uid: entry.uid,
          gid: entry.gid,
          atimeMs: entry.atime,
          mtimeMs: entry.mtime,
          ctimeMs: entry.ctime,
          birthtimeMs: entry.birthtime,
          bigint,
        };

        if (entry.isFile()) {
          let fileSize = size;
          if (fileSize === undefined) {
            fileSize = entry.isDynamic() ?
              entry.getContentSync().length :
              entry.content.length;
          }
          return createFileStats(fileSize, options);
        } else if (entry.isDirectory()) {
          return createDirectoryStats(options);
        } else if (entry.isSymbolicLink()) {
          return createSymlinkStats(entry.target.length, options);
        }

        throw new ERR_INVALID_STATE('Unknown entry type');
      }

      #ensurePopulated(entry, path) {
        if (entry.isDirectory() && !entry.populated && entry.populate) {

          const scopedVfs = {
            addFile: (name, content, opts) => {
              const fileEntry = new MemoryEntry(TYPE_FILE, opts);
              if (typeof content === 'function') {
                fileEntry.content = Buffer.alloc(0);
                fileEntry.contentProvider = content;
              } else {
                fileEntry.content = typeof content === 'string' ? Buffer.from(content) : content;
              }
              entry.children.set(name, fileEntry);
            },
            addDirectory: (name, populate, opts) => {
              const dirEntry = new MemoryEntry(TYPE_DIR, opts);
              dirEntry.children = new SafeMap();
              if (typeof populate === 'function') {
                dirEntry.populate = populate;
                dirEntry.populated = false;
              }
              entry.children.set(name, dirEntry);
            },
            addSymlink: (name, target, opts) => {
              const symlinkEntry = new MemoryEntry(TYPE_SYMLINK, opts);
              symlinkEntry.target = target;
              entry.children.set(name, symlinkEntry);
            },
          };
          entry.populate(scopedVfs);
          entry.populated = true;
        }
      }

      openSync(path, flags, mode) {
        const normalized = this.#normalizePath(path);
        const access = decodeOpenFlags(flags);

        if (this.readonly && (access.writable || access.create)) {
          throw createEROFS('open', path);
        }

        let entry;
        try {
          entry = this.#getEntry(normalized, 'open');

          if (access.create && access.exclusive) {
            throw createEEXIST('open', path);
          }
        } catch (err) {
          if (err.code !== 'ENOENT' || !access.create) throw err;

          const parent = this.#ensureParent(normalized, false, 'open');
          const name = pathPosix.basename(normalized);
          entry = new MemoryEntry(TYPE_FILE, { mode });
          entry.content = Buffer.alloc(0);
          parent.children.set(name, entry);
          const now = DateNow();
          parent.mtime = now;
          parent.ctime = now;
        }

        if (entry.isDirectory()) {
          throw createEISDIR('open', path);
        }

        if (entry.isSymbolicLink()) {

          throw createEINVAL('open', path);
        }

        const getStats = (size) => this.#createStats(entry, size);
        return new MemoryFileHandle(normalized, flags, mode ?? entry.mode, entry.content, entry, getStats);
      }

      async open(path, flags, mode) {
        return this.openSync(path, flags, mode);
      }

      statSync(path, options) {
        const entry = this.#getEntry(path, 'stat', true);
        return this.#createStats(entry, undefined, options?.bigint);
      }

      async stat(path, options) {
        return this.statSync(path, options);
      }

      lstatSync(path, options) {
        const entry = this.#getEntry(path, 'lstat', false);
        return this.#createStats(entry, undefined, options?.bigint);
      }

      async lstat(path, options) {
        return this.lstatSync(path, options);
      }

      readdirSync(path, options) {
        const entry = this.#getEntry(path, 'scandir', true);
        if (!entry.isDirectory()) {
          throw createENOTDIR('scandir', path);
        }

        this.#ensurePopulated(entry, path);

        const normalized = this.#normalizePath(path);
        const withFileTypes = options?.withFileTypes === true;
        const recursive = options?.recursive === true;

        if (recursive) {
          return this.#readdirRecursive(entry, normalized, withFileTypes);
        }

        if (withFileTypes) {
          const dirents = [];
          for (const { 0: name, 1: childEntry } of entry.children) {
            let type;
            if (childEntry.isSymbolicLink()) {
              type = UV_DIRENT_LINK;
            } else if (childEntry.isDirectory()) {
              type = UV_DIRENT_DIR;
            } else {
              type = UV_DIRENT_FILE;
            }
            ArrayPrototypePush(dirents, new Dirent(name, type, normalized));
          }
          return dirents;
        }

        return ArrayFrom(entry.children.keys());
      }

      #readdirRecursive(dirEntry, dirPath, withFileTypes) {
        const results = [];

        const active = new SafeSet();

        const enter = (entry, currentPath, relativePath) => {
          this.#ensurePopulated(entry, currentPath);
          active.add(entry);
          ArrayPrototypePush(stack, {
            entry,
            currentPath,
            relativePath,
            children: ArrayFrom(entry.children),
            index: 0,
          });
        };

        const stack = [];
        enter(dirEntry, dirPath, '');

        while (stack.length > 0) {
          const frame = stack[stack.length - 1];
          if (frame.index >= frame.children.length) {
            active.delete(frame.entry);
            ArrayPrototypePop(stack);
            continue;
          }

          const { 0: name, 1: childEntry } = frame.children[frame.index++];
          const childRelative = frame.relativePath ?
            frame.relativePath + '/' + name : name;

          if (withFileTypes) {
            let type;
            if (childEntry.isSymbolicLink()) {
              type = UV_DIRENT_LINK;
            } else if (childEntry.isDirectory()) {
              type = UV_DIRENT_DIR;
            } else {
              type = UV_DIRENT_FILE;
            }
            ArrayPrototypePush(results, new Dirent(childRelative, type, dirPath));
          } else {
            ArrayPrototypePush(results, childRelative);
          }

          let resolvedChild = childEntry;
          if (childEntry.isSymbolicLink()) {
            const targetPath = this.#resolveSymlinkTarget(
              pathPosix.join(frame.currentPath, name), childEntry.target,
            );
            const result = this.#lookupEntry(targetPath, true, 0);
            if (result.entry) {
              resolvedChild = result.entry;
            }
          }
          if (resolvedChild.isDirectory() && !active.has(resolvedChild)) {
            enter(resolvedChild, pathPosix.join(frame.currentPath, name),
                  childRelative);
          }
        }

        return results;
      }

      async readdir(path, options) {
        return this.readdirSync(path, options);
      }

      mkdirSync(path, options) {
        if (this.readonly) {
          throw createEROFS('mkdir', path);
        }

        const normalized = this.#normalizePath(path);
        const recursive = options?.recursive === true;

        const existing = this.#lookupEntry(normalized, true);
        if (existing.entry) {
          if (existing.entry.isDirectory() && recursive) {

            return undefined;
          }
          throw createEEXIST('mkdir', path);
        }

        if (recursive) {

          const segments = this.#splitPath(normalized);
          let current = this[kRoot];
          let currentPath = '/';
          let resolvedCurrentPath = '/';
          let firstCreated;

          for (const segment of segments) {
            currentPath = pathPosix.join(currentPath, segment);
            const resolvedPath = pathPosix.join(resolvedCurrentPath, segment);
            this.#ensurePopulated(current, resolvedCurrentPath);
            let entry = current.children.get(segment);
            if (!entry) {
              entry = new MemoryEntry(TYPE_DIR, { mode: options?.mode });
              entry.children = new SafeMap();
              current.children.set(segment, entry);
              if (firstCreated === undefined) {
                firstCreated = currentPath;
              }
              resolvedCurrentPath = resolvedPath;
            } else if (entry.isSymbolicLink()) {
              const targetPath = this.#resolveSymlinkTarget(resolvedPath, entry.target);
              const result = this.#lookupEntry(targetPath, true, 0);
              if (result.eloop) {
                throw createELOOP('mkdir', path);
              }
              if (!result.entry) {
                throw createENOENT('mkdir', path);
              }
              entry = result.entry;
              resolvedCurrentPath = result.resolvedPath;
            } else {
              resolvedCurrentPath = resolvedPath;
            }

            if (!entry.isDirectory()) {
              throw createENOTDIR('mkdir', path);
            }
            current = entry;
          }
          return firstCreated;
        }

        const parent = this.#ensureParent(normalized, false, 'mkdir');
        const name = pathPosix.basename(normalized);
        const entry = new MemoryEntry(TYPE_DIR, { mode: options?.mode });
        entry.children = new SafeMap();
        parent.children.set(name, entry);
        const now = DateNow();
        parent.mtime = now;
        parent.ctime = now;
        return undefined;
      }

      async mkdir(path, options) {
        return this.mkdirSync(path, options);
      }

      rmdirSync(path) {
        if (this.readonly) {
          throw createEROFS('rmdir', path);
        }

        const normalized = this.#normalizePath(path);
        const entry = this.#getEntry(normalized, 'rmdir', false);

        if (!entry.isDirectory()) {
          throw createENOTDIR('rmdir', path);
        }

        if (entry.children.size > 0) {
          throw createENOTEMPTY('rmdir', path);
        }

        const parent = this.#ensureParent(normalized, false, 'rmdir');
        const name = pathPosix.basename(normalized);
        parent.children.delete(name);
        const now = DateNow();
        parent.mtime = now;
        parent.ctime = now;
      }

      async rmdir(path) {
        this.rmdirSync(path);
      }

      unlinkSync(path) {
        if (this.readonly) {
          throw createEROFS('unlink', path);
        }

        const normalized = this.#normalizePath(path);
        const entry = this.#getEntry(normalized, 'unlink', false);

        if (entry.isDirectory()) {
          throw createEISDIR('unlink', path);
        }

        const parent = this.#ensureParent(normalized, false, 'unlink');
        const name = pathPosix.basename(normalized);
        parent.children.delete(name);
        entry.nlink--;
        const now = DateNow();
        parent.mtime = now;
        parent.ctime = now;
      }

      async unlink(path) {
        this.unlinkSync(path);
      }

      renameSync(oldPath, newPath) {
        if (this.readonly) {
          throw createEROFS('rename', oldPath);
        }

        const normalizedOld = this.#normalizePath(oldPath);
        const normalizedNew = this.#normalizePath(newPath);

        const entry = this.#getEntry(normalizedOld, 'rename', false);

        const newParent = this.#ensureParent(normalizedNew, false, 'rename');
        const newName = pathPosix.basename(normalizedNew);

        if (entry.isDirectory()) {

          const { resolvedPath: resolvedOld } = this.#lookupEntry(normalizedOld, false);
          const { resolvedPath: resolvedParent } = this.#lookupEntry(pathPosix.dirname(normalizedNew));
          if (resolvedParent === resolvedOld ||
              StringPrototypeStartsWith(resolvedParent, pathPosix.join(resolvedOld, '/'))) {
            throw createEINVAL('rename', oldPath);
          }
        }

        const existingDest = newParent.children.get(newName);
        if (existingDest === entry) {

          return;
        }
        if (existingDest) {

          if (existingDest.isDirectory() && !entry.isDirectory()) {
            throw createEISDIR('rename', newPath);
          }

          if (!existingDest.isDirectory() && entry.isDirectory()) {
            throw createENOTDIR('rename', newPath);
          }
          if (existingDest.isDirectory()) {
            this.#ensurePopulated(existingDest, normalizedNew);

            if (existingDest.children.size > 0) {
              throw createENOTEMPTY('rename', newPath);
            }
          } else {
            existingDest.nlink--;
          }
        }

        const oldParent = this.#ensureParent(normalizedOld, false, 'rename');
        const oldName = pathPosix.basename(normalizedOld);
        oldParent.children.delete(oldName);

        newParent.children.set(newName, entry);

        const now = DateNow();
        oldParent.mtime = now;
        oldParent.ctime = now;
        if (newParent !== oldParent) {
          newParent.mtime = now;
          newParent.ctime = now;
        }
      }

      async rename(oldPath, newPath) {
        this.renameSync(oldPath, newPath);
      }

      linkSync(existingPath, newPath) {
        if (this.readonly) {
          throw createEROFS('link', newPath);
        }

        const normalizedExisting = this.#normalizePath(existingPath);
        const normalizedNew = this.#normalizePath(newPath);

        const entry = this.#getEntry(normalizedExisting, 'link', true);
        if (!entry.isFile()) {

          throw createEINVAL('link', existingPath);
        }

        const existing = this.#lookupEntry(normalizedNew, false);
        if (existing.entry) {
          throw createEEXIST('link', newPath);
        }

        const parent = this.#ensureParent(normalizedNew, false, 'link');
        const name = pathPosix.basename(normalizedNew);

        parent.children.set(name, entry);
        entry.nlink++;
        const now = DateNow();
        parent.mtime = now;
        parent.ctime = now;
      }

      async link(existingPath, newPath) {
        this.linkSync(existingPath, newPath);
      }

      readlinkSync(path, options) {
        const normalized = this.#normalizePath(path);
        const entry = this.#getEntry(normalized, 'readlink', false);

        if (!entry.isSymbolicLink()) {
          throw createEINVAL('readlink', path);
        }

        return entry.target;
      }

      async readlink(path, options) {
        return this.readlinkSync(path, options);
      }

      symlinkSync(target, path, type) {
        if (this.readonly) {
          throw createEROFS('symlink', path);
        }

        const normalized = this.#normalizePath(path);

        const existing = this.#lookupEntry(normalized, false);
        if (existing.entry) {
          throw createEEXIST('symlink', path);
        }

        const parent = this.#ensureParent(normalized, false, 'symlink');
        const name = pathPosix.basename(normalized);
        const entry = new MemoryEntry(TYPE_SYMLINK);
        entry.target = target;
        parent.children.set(name, entry);
        const now = DateNow();
        parent.mtime = now;
        parent.ctime = now;
      }

      async symlink(target, path, type) {
        this.symlinkSync(target, path, type);
      }

      realpathSync(path, options) {
        const result = this.#lookupEntry(path, true, 0);
        if (result.eloop) {
          throw createELOOP('realpath', path);
        }
        if (!result.entry) {
          throw createENOENT('realpath', path);
        }
        return result.resolvedPath;
      }

      async realpath(path, options) {
        return this.realpathSync(path, options);
      }

      chmodSync(path, mode) {
        const entry = this.#getEntry(path, 'chmod', true);

        entry.mode = (entry.mode & ~0o7777) | (mode & 0o7777);
        entry.ctime = DateNow();
      }

      lchmodSync(path, mode) {
        const entry = this.#getEntry(path, 'chmod', false);

        entry.mode = (entry.mode & ~0o7777) | (mode & 0o7777);
        entry.ctime = DateNow();
      }

      chownSync(path, uid, gid) {
        const entry = this.#getEntry(path, 'chown', true);
        if (uid >= 0) entry.uid = uid;
        if (gid >= 0) entry.gid = gid;
        entry.ctime = DateNow();
      }

      lchownSync(path, uid, gid) {
        const entry = this.#getEntry(path, 'chown', false);
        if (uid >= 0) entry.uid = uid;
        if (gid >= 0) entry.gid = gid;
        entry.ctime = DateNow();
      }

      utimesSync(path, atime, mtime) {
        const entry = this.#getEntry(path, 'utime', true);
        entry.atime = toMs(atime);
        entry.mtime = toMs(mtime);
        entry.ctime = DateNow();
      }

      lutimesSync(path, atime, mtime) {
        const entry = this.#getEntry(path, 'utime', false);
        entry.atime = toMs(atime);
        entry.mtime = toMs(mtime);
        entry.ctime = DateNow();
      }

      watch(path, options) {
        const normalized = this.#normalizePath(path);
        return new VFSWatcher(this, normalized, options);
      }

      watchAsync(path, options) {
        const normalized = this.#normalizePath(path);
        return new VFSWatchAsyncIterable(this, normalized, options);
      }

      watchFile(path, options, listener) {
        const normalized = this.#normalizePath(path);

        let watcher = this[kStatWatchers].get(normalized);
        if (!watcher) {
          watcher = new VFSStatWatcher(this, normalized, options);
          this[kStatWatchers].set(normalized, watcher);
        }

        if (listener) {
          watcher.addListener('change', listener);
        }

        return watcher;
      }

      unwatchFile(path, listener) {
        const normalized = this.#normalizePath(path);
        const watcher = this[kStatWatchers].get(normalized);

        if (!watcher) {
          return;
        }

        if (listener) {
          watcher.removeListener('change', listener);
        } else {

          watcher.removeAllListeners('change');
        }

        if (watcher.hasNoListeners()) {
          watcher.stop();
          this[kStatWatchers].delete(normalized);
        }
      }
    }

    module.exports = {
      MemoryProvider,
    };
  },

  "internal/vfs/providers/real": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      MathMin,
      Promise,
      StringPrototypeStartsWith,
    } = primordials;

    const { Buffer } = require('buffer');
    const fs = require('fs');
    const path = require('path');
    const { VirtualProvider } = require('internal/vfs/provider');
    const { VirtualFileHandle } = require('internal/vfs/file_handle');
    const {
      constants: { kWriteFileMaxChunkSize },
      getOptions,
      getValidatedPath,
    } = require('internal/fs/utils');
    const { isIterable } = require('internal/streams/utils');
    const { isArrayBufferView } = require('internal/util/types');
    const { setOwnProperty } = require('internal/util');
    const { parseFileMode, validateBoolean } = require('internal/validators');
    const {
      AbortError,
      codes: {
        ERR_METHOD_NOT_IMPLEMENTED,
      },
    } = require('internal/errors');
    const {
      createEACCES,
      createEBADF,
      createENOENT,
    } = require('internal/vfs/errors');

    const kReadFileUnknownBufferLength = 8192;

    function isCustomIterable(obj) {
      return isIterable(obj) && !isArrayBufferView(obj) && typeof obj !== 'string';
    }

    function checkAborted(signal) {
      if (signal?.aborted) {
        throw new AbortError(undefined, { cause: signal.reason });
      }
    }

    class RealFileHandle extends VirtualFileHandle {
      #fd;

      #checkClosed(syscall) {
        if (this.closed) {
          throw createEBADF(syscall);
        }
      }

      #readFileResult(buffer, bytesRead, options) {
        buffer = buffer.subarray(0, bytesRead);
        const encoding = typeof options === 'string' ? options : options?.encoding;
        if (encoding && encoding !== 'buffer') {
          buffer = buffer.toString(encoding);
        }
        return buffer;
      }

      #readFileUnknownSizeResult(buffers, totalRead, options) {
        return this.#readFileResult(
          Buffer.concat(buffers, totalRead), totalRead, options);
      }

      constructor(path, flags, mode, fd) {
        super(path, flags, mode);
        this.#fd = fd;
      }

      readSync(buffer, offset, length, position) {
        this.#checkClosed('read');
        return fs.readSync(this.#fd, buffer, offset, length, position);
      }

      async read(buffer, offset, length, position) {
        this.#checkClosed('read');
        return new Promise((resolve, reject) => {
          fs.read(this.#fd, buffer, offset, length, position, (err, bytesRead) => {
            if (err) reject(err);
            else resolve({ __proto__: null, bytesRead, buffer });
          });
        });
      }

      writeSync(buffer, offset, length, position) {
        this.#checkClosed('write');
        return fs.writeSync(this.#fd, buffer, offset, length, position);
      }

      async write(buffer, offset, length, position) {
        this.#checkClosed('write');
        return new Promise((resolve, reject) => {
          fs.write(this.#fd, buffer, offset, length, position, (err, bytesWritten) => {
            if (err) reject(err);
            else resolve({ __proto__: null, bytesWritten, buffer });
          });
        });
      }

      readFileSync(options) {
        this.#checkClosed('read');
        const size = fs.fstatSync(this.#fd).size;
        if (size === 0) {
          const buffers = [];
          let totalRead = 0;

          while (true) {
            const buffer = Buffer.allocUnsafe(kReadFileUnknownBufferLength);
            const read = fs.readSync(
              this.#fd, buffer, 0, buffer.byteLength, totalRead);
            if (read === 0) break;
            ArrayPrototypePush(buffers, buffer.subarray(0, read));
            totalRead += read;
          }

          return this.#readFileUnknownSizeResult(buffers, totalRead, options);
        }

        const buffer = Buffer.allocUnsafe(size);
        let bytesRead = 0;
        while (bytesRead < buffer.byteLength) {
          const read = fs.readSync(
            this.#fd,
            buffer,
            bytesRead,
            buffer.byteLength - bytesRead,
            bytesRead,
          );
          if (read === 0) break;
          bytesRead += read;
        }

        return this.#readFileResult(buffer, bytesRead, options);
      }

      async readFile(options) {
        this.#checkClosed('read');
        const size = (await this.stat()).size;
        if (size === 0) {
          const buffers = [];
          let totalRead = 0;

          while (true) {
            const buffer = Buffer.allocUnsafe(kReadFileUnknownBufferLength);
            const { bytesRead: read } = await this.read(
              buffer,
              0,
              buffer.byteLength,
              totalRead,
            );
            if (read === 0) break;
            ArrayPrototypePush(buffers, buffer.subarray(0, read));
            totalRead += read;
          }

          return this.#readFileUnknownSizeResult(buffers, totalRead, options);
        }

        const buffer = Buffer.allocUnsafe(size);
        let bytesRead = 0;
        while (bytesRead < buffer.byteLength) {
          const { bytesRead: read } = await this.read(
            buffer,
            bytesRead,
            buffer.byteLength - bytesRead,
            bytesRead,
          );
          if (read === 0) break;
          bytesRead += read;
        }

        return this.#readFileResult(buffer, bytesRead, options);
      }

      writeFileSync(data, options) {
        this.#checkClosed('write');
        fs.writeFileSync(this.#fd, data, options);
      }

      async #writeAll(buffer, signal) {
        let written = 0;
        while (written < buffer.byteLength) {
          checkAborted(signal);
          const { bytesWritten } = await this.write(
            buffer,
            written,
            MathMin(kWriteFileMaxChunkSize, buffer.byteLength - written),
            null);
          written += bytesWritten;
        }
      }

      #fsync() {
        this.#checkClosed('fsync');
        return new Promise((resolve, reject) => {
          fs.fsync(this.#fd, (err) => {
            if (err) reject(err);
            else resolve();
          });
        });
      }

      async writeFile(data, options) {
        this.#checkClosed('write');
        if (!isCustomIterable(data)) {
          return new Promise((resolve, reject) => {
            fs.writeFile(this.#fd, data, options, (err) => {
              if (err) reject(err);
              else resolve();
            });
          });
        }

        const opts = getOptions(options, {
          encoding: 'utf8',
          mode: 0o666,
          flush: false,
        });
        const flush = opts.flush ?? false;
        validateBoolean(flush, 'options.flush');
        parseFileMode(opts.mode, 'mode', 0o666);

        checkAborted(opts.signal);

        const encoding = opts.encoding || 'utf8';
        for await (const chunk of data) {
          await this.#writeAll(
            isArrayBufferView(chunk) ? chunk : Buffer.from(chunk, encoding),
            opts.signal);

          checkAborted(opts.signal);
        }
        if (flush) await this.#fsync();
      }

      statSync(options) {
        this.#checkClosed('fstat');
        return fs.fstatSync(this.#fd, options);
      }

      async stat(options) {
        this.#checkClosed('fstat');
        return new Promise((resolve, reject) => {
          fs.fstat(this.#fd, options, (err, stats) => {
            if (err) reject(err);
            else resolve(stats);
          });
        });
      }

      truncateSync(len = 0) {
        this.#checkClosed('ftruncate');
        fs.ftruncateSync(this.#fd, len);
      }

      async truncate(len = 0) {
        this.#checkClosed('ftruncate');
        return new Promise((resolve, reject) => {
          fs.ftruncate(this.#fd, len, (err) => {
            if (err) reject(err);
            else resolve();
          });
        });
      }

      closeSync() {
        if (!this.closed) {
          fs.closeSync(this.#fd);
          super.closeSync();
        }
      }

      async close() {
        if (!this.closed) {
          return new Promise((resolve, reject) => {
            fs.close(this.#fd, (err) => {
              if (err) reject(err);
              else {
                super.closeSync();
                resolve();
              }
            });
          });
        }
      }
    }

    class RealFSProvider extends VirtualProvider {
      #rootPath;

      constructor(rootPath) {
        super();

        this.#rootPath = path.resolve(getValidatedPath(rootPath, 'rootPath'));
        setOwnProperty(this, 'readonly', false);
        setOwnProperty(this, 'supportsSymlinks', true);
      }

      get rootPath() {
        return this.#rootPath;
      }

      #resolvePath(vfsPath, followSymlinks = true) {

        let normalized = vfsPath;
        if (normalized.startsWith('/')) {
          normalized = normalized.slice(1);
        }

        const realPath = path.resolve(this.#rootPath, normalized);

        const rootWithSep = this.#rootPath.endsWith(path.sep) ?
          this.#rootPath :
          this.#rootPath + path.sep;

        if (realPath !== this.#rootPath && !StringPrototypeStartsWith(realPath, rootWithSep)) {
          throw createENOENT('open', vfsPath);
        }

        if (followSymlinks) {
          try {
            const resolved = fs.realpathSync(realPath);
            if (resolved !== this.#rootPath &&
                !StringPrototypeStartsWith(resolved, rootWithSep)) {
              throw createENOENT('open', vfsPath);
            }
            return resolved;
          } catch (err) {
            if (err?.code !== 'ENOENT') throw err;

            this.#verifyAncestorInRoot(realPath, rootWithSep, vfsPath);
            return realPath;
          }
        }

        this.#verifyAncestorInRoot(realPath, rootWithSep, vfsPath);
        return realPath;
      }

      #verifyAncestorInRoot(realPath, rootWithSep, vfsPath) {
        let current = path.dirname(realPath);
        while (current.length >= this.#rootPath.length) {
          try {
            const resolved = fs.realpathSync(current);
            if (resolved !== this.#rootPath &&
                !StringPrototypeStartsWith(resolved, rootWithSep)) {
              throw createENOENT('open', vfsPath);
            }
            return;
          } catch (err) {
            if (err?.code !== 'ENOENT') throw err;
            current = path.dirname(current);
          }
        }
      }

      openSync(vfsPath, flags, mode) {
        const realPath = this.#resolvePath(vfsPath);
        const fd = fs.openSync(realPath, flags, mode);
        return new RealFileHandle(vfsPath, flags, mode ?? 0o644, fd);
      }

      async open(vfsPath, flags, mode) {
        const realPath = this.#resolvePath(vfsPath);
        return new Promise((resolve, reject) => {
          fs.open(realPath, flags, mode, (err, fd) => {
            if (err) reject(err);
            else resolve(new RealFileHandle(vfsPath, flags, mode ?? 0o644, fd));
          });
        });
      }

      statSync(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath);
        return fs.statSync(realPath, options);
      }

      async stat(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath);
        return fs.promises.stat(realPath, options);
      }

      lstatSync(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath, false);
        return fs.lstatSync(realPath, options);
      }

      async lstat(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath, false);
        return fs.promises.lstat(realPath, options);
      }

      readdirSync(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath);
        return fs.readdirSync(realPath, options);
      }

      async readdir(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath);
        return fs.promises.readdir(realPath, options);
      }

      mkdirSync(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath);
        return fs.mkdirSync(realPath, options);
      }

      async mkdir(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath);
        return fs.promises.mkdir(realPath, options);
      }

      rmdirSync(vfsPath) {
        const realPath = this.#resolvePath(vfsPath);
        fs.rmdirSync(realPath);
      }

      async rmdir(vfsPath) {
        const realPath = this.#resolvePath(vfsPath);
        return fs.promises.rmdir(realPath);
      }

      unlinkSync(vfsPath) {
        const realPath = this.#resolvePath(vfsPath);
        fs.unlinkSync(realPath);
      }

      async unlink(vfsPath) {
        const realPath = this.#resolvePath(vfsPath);
        return fs.promises.unlink(realPath);
      }

      renameSync(oldVfsPath, newVfsPath) {
        const oldRealPath = this.#resolvePath(oldVfsPath);
        const newRealPath = this.#resolvePath(newVfsPath);
        fs.renameSync(oldRealPath, newRealPath);
      }

      async rename(oldVfsPath, newVfsPath) {
        const oldRealPath = this.#resolvePath(oldVfsPath);
        const newRealPath = this.#resolvePath(newVfsPath);
        return fs.promises.rename(oldRealPath, newRealPath);
      }

      readlinkSync(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath, false);
        const target = fs.readlinkSync(realPath, options);

        if (path.isAbsolute(target)) {
          const rootWithSep = this.#rootPath + path.sep;
          if (target === this.#rootPath) {
            return '/';
          }
          if (StringPrototypeStartsWith(target, rootWithSep)) {
            return '/' + target.slice(rootWithSep.length).replace(/\\/g, '/');
          }
        }
        return target;
      }

      async readlink(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath, false);
        const target = await fs.promises.readlink(realPath, options);

        if (path.isAbsolute(target)) {
          const rootWithSep = this.#rootPath + path.sep;
          if (target === this.#rootPath) {
            return '/';
          }
          if (StringPrototypeStartsWith(target, rootWithSep)) {
            return '/' + target.slice(rootWithSep.length).replace(/\\/g, '/');
          }
        }
        return target;
      }

      symlinkSync(target, vfsPath, type) {

        if (path.isAbsolute(target)) {
          throw createEACCES('symlink', vfsPath);
        }
        const realPath = this.#resolvePath(vfsPath);
        const resolvedTarget = path.resolve(path.dirname(realPath), target);
        const rootWithSep = this.#rootPath.endsWith(path.sep) ?
          this.#rootPath : this.#rootPath + path.sep;
        if (resolvedTarget !== this.#rootPath &&
            !StringPrototypeStartsWith(resolvedTarget, rootWithSep)) {
          throw createEACCES('symlink', vfsPath);
        }
        fs.symlinkSync(target, realPath, type);
      }

      async symlink(target, vfsPath, type) {

        if (path.isAbsolute(target)) {
          throw createEACCES('symlink', vfsPath);
        }
        const realPath = this.#resolvePath(vfsPath);
        const resolvedTarget = path.resolve(path.dirname(realPath), target);
        const rootWithSep = this.#rootPath.endsWith(path.sep) ?
          this.#rootPath : this.#rootPath + path.sep;
        if (resolvedTarget !== this.#rootPath &&
            !StringPrototypeStartsWith(resolvedTarget, rootWithSep)) {
          throw createEACCES('symlink', vfsPath);
        }
        return fs.promises.symlink(target, realPath, type);
      }

      #resolvedToVfsPath(resolved, vfsPath, syscall) {
        const rel = path.relative(this.#rootPath, resolved);
        if (rel === '') return '/';
        if (rel === '..' ||
            StringPrototypeStartsWith(rel, '..' + path.sep) ||
            path.isAbsolute(rel)) {
          throw createEACCES(syscall, vfsPath);
        }
        return '/' + rel.replace(/\\/g, '/');
      }

      realpathSync(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath);
        const resolved = fs.realpathSync(realPath, options);
        return this.#resolvedToVfsPath(resolved, vfsPath, 'realpath');
      }

      async realpath(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath);
        const resolved = await fs.promises.realpath(realPath, options);
        return this.#resolvedToVfsPath(resolved, vfsPath, 'realpath');
      }

      accessSync(vfsPath, mode) {
        const realPath = this.#resolvePath(vfsPath);
        fs.accessSync(realPath, mode);
      }

      async access(vfsPath, mode) {
        const realPath = this.#resolvePath(vfsPath);
        return fs.promises.access(realPath, mode);
      }

      lchmodSync(vfsPath, mode) {
        if (fs.lchmodSync === undefined) {
          throw new ERR_METHOD_NOT_IMPLEMENTED('lchmodSync');
        }
        const realPath = this.#resolvePath(vfsPath, false);
        fs.lchmodSync(realPath, mode);
      }

      copyFileSync(srcVfsPath, destVfsPath, mode) {
        const srcRealPath = this.#resolvePath(srcVfsPath);
        const destRealPath = this.#resolvePath(destVfsPath);
        fs.copyFileSync(srcRealPath, destRealPath, mode);
      }

      async copyFile(srcVfsPath, destVfsPath, mode) {
        const srcRealPath = this.#resolvePath(srcVfsPath);
        const destRealPath = this.#resolvePath(destVfsPath);
        return fs.promises.copyFile(srcRealPath, destRealPath, mode);
      }

      get supportsWatch() {
        return true;
      }

      watch(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath);
        return fs.watch(realPath, options);
      }

      watchAsync(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath);
        return fs.promises.watch(realPath, options);
      }

      watchFile(vfsPath, options) {
        const realPath = this.#resolvePath(vfsPath);
        return fs.watchFile(realPath, options, () => {});
      }

      unwatchFile(vfsPath, listener) {
        const realPath = this.#resolvePath(vfsPath);
        fs.unwatchFile(realPath, listener);
      }
    }

    module.exports = {
      RealFSProvider,
      RealFileHandle,
    };
  },

  "internal/vfs/providers/sea": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayFrom,
      ArrayPrototypeFilter,
      ArrayPrototypePop,
      ArrayPrototypePush,
      Boolean,
      ObjectKeys,
      SafeMap,
      SafeSet,
      StringPrototypeReplaceAll,
      StringPrototypeSplit,
      StringPrototypeStartsWith,
      Symbol,
      Uint8Array,
    } = primordials;

    const { Buffer } = require('buffer');
    const { posix: pathPosix } = require('path');
    const { VirtualProvider } = require('internal/vfs/provider');
    const { MemoryFileHandle } = require('internal/vfs/file_handle');
    const {
      codes: {
        ERR_INVALID_STATE,
      },
    } = require('internal/errors');
    const {
      createENOENT,
      createENOTDIR,
      createEISDIR,
      createEROFS,
    } = require('internal/vfs/errors');
    const {
      createFileStats,
      createDirectoryStats,
    } = require('internal/vfs/stats');
    const { Dirent } = require('internal/fs/utils');
    const { kEmptyObject } = require('internal/util');
    const {
      fs: {
        UV_DIRENT_FILE,
        UV_DIRENT_DIR,
      },
    } = internalBinding('constants');

    const kAssets = Symbol('kAssets');
    const kExtraFiles = Symbol('kExtraFiles');
    const kDirectories = Symbol('kDirectories');
    const kGetAsset = Symbol('kGetAsset');
    const kSizes = Symbol('kSizes');

    class SEAProvider extends VirtualProvider {

      constructor(options = kEmptyObject) {
        super();

        const { isSea, getAsset, getAssetKeys } = internalBinding('sea');

        if (!isSea()) {
          throw new ERR_INVALID_STATE(
            'SEAProvider can only be used in a Single Executable Application');
        }

        this[kGetAsset] = getAsset;

        this[kAssets] = new SafeMap();

        this[kExtraFiles] = new SafeMap();

        this[kDirectories] = new SafeMap();

        this[kSizes] = new SafeMap();

        this[kDirectories].set('/', new SafeSet());

        const keys = getAssetKeys() || [];
        for (let i = 0; i < keys.length; i++) {
          const key = keys[i];
          this[kAssets].set(this.#normalizePath(key), key);
        }
        const extraFiles = options.extraFiles;
        if (extraFiles !== undefined) {
          const paths = ObjectKeys(extraFiles);
          for (let i = 0; i < paths.length; i++) {
            const path = paths[i];
            const content = extraFiles[path];
            const buffer = typeof content === 'string' ?
              Buffer.from(content) : content;
            const normalized = this.#normalizePath(path);
            this[kExtraFiles].set(normalized, buffer);
            this[kSizes].set(normalized, buffer.length);
          }
        }

        for (const path of this.#filePaths()) {
          const parts = ArrayPrototypeFilter(
            StringPrototypeSplit(path, '/'), Boolean);
          let currentPath = '/';
          for (let i = 0; i < parts.length - 1; i++) {
            const parentPath = currentPath;
            currentPath = pathPosix.join(currentPath, parts[i]);
            if (!this[kDirectories].has(currentPath)) {
              this[kDirectories].set(currentPath, new SafeSet());
            }
            this[kDirectories].get(parentPath).add(parts[i]);
          }
          if (parts.length > 0) {
            this[kDirectories].get(pathPosix.dirname(path)).add(
              pathPosix.basename(path));
          }
        }
      }

      get readonly() {
        return true;
      }

      get supportsSymlinks() {
        return false;
      }

      * #filePaths() {
        yield* this[kAssets].keys();
        yield* this[kExtraFiles].keys();
      }

      #normalizePath(path) {
        let normalized = StringPrototypeReplaceAll(path, '\\', '/');
        if (!StringPrototypeStartsWith(normalized, '/')) {
          normalized = '/' + normalized;
        }
        return pathPosix.normalize(normalized);
      }

      #isFile(path) {
        return this[kAssets].has(path) || this[kExtraFiles].has(path);
      }

      #isDirectory(path) {
        return this[kDirectories].has(path);
      }

      #getContent(path) {
        const extra = this[kExtraFiles].get(path);
        if (extra !== undefined) {
          return Buffer.from(extra);
        }
        const key = this[kAssets].get(path);
        if (key === undefined) {
          throw createENOENT('open', path);
        }

        const content = Buffer.from(new Uint8Array(this[kGetAsset](key)));
        this[kSizes].set(path, content.length);
        return content;
      }

      #getSize(path) {
        let size = this[kSizes].get(path);
        if (size === undefined) {
          size = this.#getContent(path).length;
        }
        return size;
      }

      openSync(path, flags, mode) {

        const normalizedFlags = typeof flags === 'number' ?
          (flags === 0 ? 'r' : null) : flags;
        if (normalizedFlags !== 'r') {
          throw createEROFS('open', path);
        }

        const normalized = this.#normalizePath(path);

        if (this.#isDirectory(normalized)) {
          throw createEISDIR('open', path);
        }
        if (!this.#isFile(normalized)) {
          throw createENOENT('open', path);
        }

        const content = this.#getContent(normalized);
        const getStats = () => createFileStats(content.length, { mode: 0o444 });
        return new MemoryFileHandle(normalized, 'r', 0o444, content, null,
                                    getStats);
      }

      async open(path, flags, mode) {
        return this.openSync(path, flags, mode);
      }

      statSync(path, options) {
        const normalized = this.#normalizePath(path);

        if (this.#isDirectory(normalized)) {
          return createDirectoryStats({ mode: 0o555, bigint: options?.bigint });
        }
        if (this.#isFile(normalized)) {
          return createFileStats(this.#getSize(normalized),
                                 { mode: 0o444, bigint: options?.bigint });
        }
        throw createENOENT('stat', path);
      }

      async stat(path, options) {
        return this.statSync(path, options);
      }

      readdirSync(path, options) {
        const normalized = this.#normalizePath(path);

        if (!this.#isDirectory(normalized)) {
          if (this.#isFile(normalized)) {
            throw createENOTDIR('scandir', path);
          }
          throw createENOENT('scandir', path);
        }

        const withFileTypes = options?.withFileTypes === true;
        const recursive = options?.recursive === true;

        if (recursive) {
          return this.#readdirRecursive(normalized, withFileTypes);
        }

        const names = ArrayFrom(this[kDirectories].get(normalized));
        if (!withFileTypes) {
          return names;
        }

        const dirents = [];
        for (let i = 0; i < names.length; i++) {
          const childPath = pathPosix.join(normalized, names[i]);
          const type = this.#isDirectory(childPath) ?
            UV_DIRENT_DIR : UV_DIRENT_FILE;
          ArrayPrototypePush(dirents, new Dirent(names[i], type, normalized));
        }
        return dirents;
      }

      #readdirRecursive(dirPath, withFileTypes) {
        const results = [];

        const stack = [{
          path: dirPath,
          relative: '',
          children: ArrayFrom(this[kDirectories].get(dirPath)),
          index: 0,
        }];

        while (stack.length > 0) {
          const frame = stack[stack.length - 1];
          if (frame.index >= frame.children.length) {
            ArrayPrototypePop(stack);
            continue;
          }

          const name = frame.children[frame.index++];
          const childPath = pathPosix.join(frame.path, name);
          const childRelative = frame.relative ?
            `${frame.relative}/${name}` : name;
          const isDir = this.#isDirectory(childPath);

          if (withFileTypes) {
            const type = isDir ? UV_DIRENT_DIR : UV_DIRENT_FILE;
            ArrayPrototypePush(results,
                               new Dirent(childRelative, type, dirPath));
          } else {
            ArrayPrototypePush(results, childRelative);
          }

          if (isDir) {
            ArrayPrototypePush(stack, {
              path: childPath,
              relative: childRelative,
              children: ArrayFrom(this[kDirectories].get(childPath)),
              index: 0,
            });
          }
        }

        return results;
      }

      async readdir(path, options) {
        return this.readdirSync(path, options);
      }
    }

    module.exports = {
      SEAProvider,
    };
  },

  "internal/vfs/providers/ziparchive": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      MathMax,
      MathMin,
      Number,
      SafeMap,
      StringPrototypeIndexOf,
      StringPrototypeSlice,
      StringPrototypeStartsWith,
      SymbolAsyncDispose,
      SymbolDispose,
    } = primordials;

    const { Buffer } = require('buffer');
    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
      },
    } = require('internal/errors');
    const { VirtualProvider } = require('internal/vfs/provider');
    const {
      VirtualFileHandle,
      decodeOpenFlags,
      kAccess,
    } = require('internal/vfs/file_handle');
    const {
      createEBADF,
      createEEXIST,
      createEINVAL,
      createEISDIR,
      createENOENT,
      createENOTDIR,
      createENOTEMPTY,
      createEROFS,
    } = require('internal/vfs/errors');
    const { createFileStats, createDirectoryStats } = require('internal/vfs/stats');
    const { Dirent } = require('internal/fs/utils');
    const {
      fs: {
        UV_DIRENT_DIR,
        UV_DIRENT_FILE,
      },
    } = internalBinding('constants');
    const { ZipBuffer, ZipFile } = require('internal/zip');

    const EMPTY_BUFFER = Buffer.alloc(0);

    function normalize(vfsPath) {
      return StringPrototypeStartsWith(vfsPath, '/') ? StringPrototypeSlice(vfsPath, 1) : vfsPath;
    }

    function isCurrentPosition(position) {
      return position === null || position === undefined || position === -1;
    }

    function isWriteTruncate(flags) {
      return decodeOpenFlags(flags).truncate;
    }

    function isExclusive(flags) {
      const access = decodeOpenFlags(flags);
      return access.create && access.exclusive;
    }

    function mustExist(flags) {
      return !decodeOpenFlags(flags).create;
    }

    function isWritableFlag(flags) {
      return decodeOpenFlags(flags).writable;
    }

    function renameOptions(entry) {
      return {
        mode: entry.mode || undefined,
        modified: entry.modified,
        method: entry.method === 0 ? 'store' : entry.method === 93 ? 'zstd' : 'deflate',
      };
    }

    function getDirectoryRenames(source, oldName, newName) {
      const entries = [];
      const prefix = `${oldName}/`;
      for (const name of source.keys()) {
        if (StringPrototypeStartsWith(name, prefix)) {
          ArrayPrototypePush(entries, {
            oldName: name,
            newName: newName + StringPrototypeSlice(name, oldName.length),
          });
        }
      }
      return entries;
    }

    class ZipFileHandle extends VirtualFileHandle {
      #source;
      #name;
      #buffer;
      #size;
      #dirty = false;
      #entryMode;
      #modified;

      constructor(path, flags, mode, source, name, initial, entry = null, dirty = false) {
        super(path, flags, mode);

        this.#entryMode = entry === null ? this.mode : (entry.mode || 0o644);
        this.#modified = entry === null ? null : entry.modified;

        this.#dirty = dirty;
        this.#source = source;
        this.#name = name;
        this.#buffer = initial;
        this.#size = initial.length;
      }

      #checkReadable() {
        if (!this[kAccess].readable) throw createEBADF('read');
      }
      #checkWritable() {
        if (!this[kAccess].writable) throw createEBADF('write');
      }
      #ensureCapacity(size) {
        if (size <= this.#buffer.length) return;
        const capacity = MathMax(size, this.#buffer.length * 2);
        const grown = Buffer.alloc(capacity);
        this.#buffer.copy(grown, 0, 0, this.#size);
        this.#buffer = grown;
      }

      #doRead(buffer, offset, length, position) {
        this.#checkReadable();
        const useCurrent = isCurrentPosition(position);

        const pos = useCurrent ? this.position : Number(position);
        const available = MathMax(0, this.#size - pos);
        const bytesRead = MathMin(length, available);
        if (bytesRead > 0) this.#buffer.copy(buffer, offset, pos, pos + bytesRead);
        if (useCurrent) this.position = pos + bytesRead;
        return { __proto__: null, bytesRead, buffer };
      }
      async read(buffer, offset, length, position) {
        return this.#doRead(buffer, offset, length, position);
      }

      readSync(buffer, offset, length, position) {
        return this.#doRead(buffer, offset, length, position).bytesRead;
      }

      #doWrite(buffer, offset, length, position) {
        this.#checkWritable();
        const useCurrent = isCurrentPosition(position);
        const pos = this[kAccess].append ? this.#size : (useCurrent ? this.position : Number(position));
        this.#ensureCapacity(pos + length);
        buffer.copy(this.#buffer, pos, offset, offset + length);
        if (pos + length > this.#size) this.#size = pos + length;
        this.#dirty = true;
        if (useCurrent) this.position = pos + length;
        return { __proto__: null, bytesWritten: length, buffer };
      }
      async write(buffer, offset, length, position) {
        return this.#doWrite(buffer, offset, length, position);
      }
      writeSync(buffer, offset, length, position) {
        return this.#doWrite(buffer, offset, length, position).bytesWritten;
      }

      #doReadFile(options) {
        this.#checkReadable();
        const encoding = typeof options === 'string' ? options : options?.encoding;
        const content = this.#buffer.subarray(0, this.#size);
        return encoding && encoding !== 'buffer' ? content.toString(encoding) : Buffer.from(content);
      }
      async readFile(options) {
        return this.#doReadFile(options);
      }
      readFileSync(options) {
        return this.#doReadFile(options);
      }

      #doWriteFile(data, options) {
        const content = typeof data === 'string' ? Buffer.from(data, options?.encoding) : Buffer.from(data);
        this.#doWrite(content, 0, content.length, null);
      }
      async writeFile(data, options) {
        this.#doWriteFile(data, options);
      }
      writeFileSync(data, options) {
        this.#doWriteFile(data, options);
      }

      #doStat() {
        return createFileStats(this.#size, {
          __proto__: null,
          mode: this.#entryMode,
          mtimeMs: this.#dirty || this.#modified === null ? undefined : this.#modified.getTime(),
        });
      }
      async stat(options) {
        return this.#doStat();
      }
      statSync(options) {
        return this.#doStat();
      }

      #doTruncate(len) {
        this.#checkWritable();
        this.#ensureCapacity(len);

        if (len > this.#size) this.#buffer.fill(0, this.#size, len);
        this.#size = len;
        this.#dirty = true;
      }
      async truncate(len = 0) {
        this.#doTruncate(len);
      }
      truncateSync(len = 0) {
        this.#doTruncate(len);
      }

      async close() {
        if (this.#dirty && isWritableFlag(this.flags)) {
          await this.#source.add(this.#name, this.#buffer.subarray(0, this.#size),
                                 { __proto__: null, mode: this.#entryMode });
        }
        await super.close();
      }
      closeSync() {
        if (this.#dirty && isWritableFlag(this.flags)) {
          this.#source.addSync(this.#name, this.#buffer.subarray(0, this.#size),
                               { __proto__: null, mode: this.#entryMode });
        }
        super.closeSync();
      }
    }

    class ZipProvider extends VirtualProvider {
      #source;

      constructor(source) {
        super();
        if (!(source instanceof ZipBuffer) && !(source instanceof ZipFile)) {
          throw new ERR_INVALID_ARG_TYPE('source', ['ZipBuffer', 'ZipFile'], source);
        }
        this.#source = source;
      }

      get readonly() { return !this.#source.writable; }

      async #getEntry(name) {
        return this.#source.has(name) ? this.#source.get(name) : null;
      }

      #getEntrySync(name) {
        if (!this.#source.has(name)) return null;

        return typeof this.#source.getSync === 'function' ?
          this.#source.getSync(name) : this.#source.get(name);
      }

      #deleteEntrySync(name) {

        return typeof this.#source.deleteSync === 'function' ?
          this.#source.deleteSync(name) : this.#source.delete(name);
      }

      #isDirectory(name) {
        const prefix = `${name}/`;
        if (this.#source.has(prefix)) return true;
        for (const key of this.#source.keys()) {
          if (StringPrototypeStartsWith(key, prefix)) return true;
        }
        return false;
      }

      #validateParentDirectories(name, syscall, path) {
        let slash = StringPrototypeIndexOf(name, '/');
        while (slash !== -1) {
          if (this.#source.has(StringPrototypeSlice(name, 0, slash))) {
            throw createENOTDIR(syscall, path);
          }
          slash = StringPrototypeIndexOf(name, '/', slash + 1);
        }
      }

      async open(path, flags, mode) {
        const name = normalize(path);
        const fileEntry = await this.#getEntry(name);
        if (fileEntry === null && this.#isDirectory(name)) {
          throw createEISDIR('open', path);
        }
        const exists = fileEntry !== null;
        if ((isWritableFlag(flags) || !mustExist(flags)) && this.readonly) {
          throw createEROFS('open', path);
        }
        if (isExclusive(flags) && exists) {
          throw createEEXIST('open', path);
        }
        if (!exists && mustExist(flags)) {
          throw createENOENT('open', path);
        }
        if (!exists) this.#validateParentDirectories(name, 'open', path);
        let initial = EMPTY_BUFFER;
        if (exists && !isWriteTruncate(flags)) {
          initial = await fileEntry.content();
        }
        return new ZipFileHandle(path, flags, mode, this.#source, name, initial,
                                 fileEntry, !exists || isWriteTruncate(flags));
      }
      openSync(path, flags, mode) {
        const name = normalize(path);
        const fileEntry = this.#getEntrySync(name);
        if (fileEntry === null && this.#isDirectory(name)) {
          throw createEISDIR('open', path);
        }
        const exists = fileEntry !== null;
        if ((isWritableFlag(flags) || !mustExist(flags)) && this.readonly) {
          throw createEROFS('open', path);
        }
        if (isExclusive(flags) && exists) {
          throw createEEXIST('open', path);
        }
        if (!exists && mustExist(flags)) {
          throw createENOENT('open', path);
        }
        if (!exists) this.#validateParentDirectories(name, 'open', path);
        let initial = EMPTY_BUFFER;
        if (exists && !isWriteTruncate(flags)) {
          initial = fileEntry.contentSync();
        }
        return new ZipFileHandle(path, flags, mode, this.#source, name, initial,
                                 fileEntry, !exists || isWriteTruncate(flags));
      }

      async stat(path, options) {
        const name = normalize(path);
        if (name === '') return createDirectoryStats({ mode: 0o755 });
        const entry = await this.#getEntry(name) ?? await this.#getEntry(`${name}/`);
        if (entry !== null) {
          return entry.isDirectory ?
            createDirectoryStats({ mode: entry.mode || 0o755, mtimeMs: entry.modified.getTime() }) :
            createFileStats(entry.size, { mode: entry.mode || 0o644, mtimeMs: entry.modified.getTime() });
        }
        if (this.#isDirectory(name)) return createDirectoryStats({ mode: 0o755 });
        throw createENOENT('stat', path);
      }
      statSync(path, options) {
        const name = normalize(path);
        if (name === '') return createDirectoryStats({ mode: 0o755 });
        const entry = this.#getEntrySync(name) ?? this.#getEntrySync(`${name}/`);
        if (entry !== null) {
          return entry.isDirectory ?
            createDirectoryStats({ mode: entry.mode || 0o755, mtimeMs: entry.modified.getTime() }) :
            createFileStats(entry.size, { mode: entry.mode || 0o644, mtimeMs: entry.modified.getTime() });
        }
        if (this.#isDirectory(name)) return createDirectoryStats({ mode: 0o755 });
        throw createENOENT('stat', path);
      }

      #readdirEntries(path, name, options, stats) {
        if (!stats.isDirectory()) throw createENOTDIR('scandir', path);
        const prefix = name === '' ? '' : `${name}/`;
        const withFileTypes = options?.withFileTypes === true;
        const recursive = options?.recursive === true;

        const children = new SafeMap();
        for (const key of this.#source.keys()) {
          if (!StringPrototypeStartsWith(key, prefix)) continue;
          const rest = StringPrototypeSlice(key, prefix.length);

          let start = 0;
          let slash = StringPrototypeIndexOf(rest, '/');
          while (slash !== -1) {
            children.set(StringPrototypeSlice(rest, 0, slash), true);
            if (!recursive) break;
            start = slash + 1;
            slash = StringPrototypeIndexOf(rest, '/', start);
          }
          if (slash === -1 && start < rest.length && !children.has(rest)) {
            children.set(rest, false);
          }
        }
        const result = [];
        for (const { 0: childName, 1: isDir } of children) {
          if (withFileTypes) {
            ArrayPrototypePush(result, new Dirent(childName, isDir ? UV_DIRENT_DIR : UV_DIRENT_FILE, name));
          } else {
            ArrayPrototypePush(result, childName);
          }
        }
        return result;
      }
      async readdir(path, options) {
        const name = normalize(path);
        return this.#readdirEntries(path, name, options, await this.stat(path));
      }
      readdirSync(path, options) {
        const name = normalize(path);
        return this.#readdirEntries(path, name, options, this.statSync(path));
      }

      async mkdir(path, options) {
        if (this.readonly) throw createEROFS('mkdir', path);
        const name = normalize(path);
        this.#validateParentDirectories(name, 'mkdir', path);
        if (await this.exists(path)) {

          if (options?.recursive && this.#isDirectory(name)) return undefined;
          throw createEEXIST('mkdir', path);
        }
        await this.#source.add(`${name}/`, EMPTY_BUFFER, { mode: options?.mode });
        return undefined;
      }
      mkdirSync(path, options) {
        if (this.readonly) throw createEROFS('mkdir', path);
        const name = normalize(path);
        this.#validateParentDirectories(name, 'mkdir', path);
        if (this.existsSync(path)) {

          if (options?.recursive && this.#isDirectory(name)) return undefined;
          throw createEEXIST('mkdir', path);
        }
        this.#source.addSync(`${name}/`, EMPTY_BUFFER, { mode: options?.mode });
        return undefined;
      }

      async rmdir(path) {
        if (this.readonly) throw createEROFS('rmdir', path);
        const name = normalize(path);
        const stats = await this.stat(path);
        if (!stats.isDirectory()) throw createENOTDIR('rmdir', path);
        const prefix = `${name}/`;
        for (const key of this.#source.keys()) {
          if (key !== prefix && StringPrototypeStartsWith(key, prefix)) {
            throw createENOTEMPTY('rmdir', path);
          }
        }
        if (!this.#source.has(prefix)) {

          throw createENOENT('rmdir', path);
        }
        await this.#source.delete(prefix);
      }
      rmdirSync(path) {
        if (this.readonly) throw createEROFS('rmdir', path);
        const name = normalize(path);
        const stats = this.statSync(path);
        if (!stats.isDirectory()) throw createENOTDIR('rmdir', path);
        const prefix = `${name}/`;
        for (const key of this.#source.keys()) {
          if (key !== prefix && StringPrototypeStartsWith(key, prefix)) {
            throw createENOTEMPTY('rmdir', path);
          }
        }
        if (!this.#source.has(prefix)) {
          throw createENOENT('rmdir', path);
        }
        this.#deleteEntrySync(prefix);
      }

      async unlink(path) {
        if (this.readonly) throw createEROFS('unlink', path);
        const name = normalize(path);
        if (!this.#source.has(name)) {
          throw this.#isDirectory(name) ? createEISDIR('unlink', path) : createENOENT('unlink', path);
        }
        await this.#source.delete(name);
      }
      unlinkSync(path) {
        if (this.readonly) throw createEROFS('unlink', path);
        const name = normalize(path);
        if (!this.#source.has(name)) {
          throw this.#isDirectory(name) ? createEISDIR('unlink', path) : createENOENT('unlink', path);
        }
        this.#deleteEntrySync(name);
      }

      async rename(oldPath, newPath) {
        if (this.readonly) throw createEROFS('rename', oldPath);
        const oldName = normalize(oldPath);
        const newName = normalize(newPath);
        const entry = await this.#getEntry(oldName);
        let entries;
        if (entry === null) {
          entries = getDirectoryRenames(this.#source, oldName, newName);
          if (entries.length === 0) throw createENOENT('rename', oldPath);
          if (StringPrototypeStartsWith(newName, `${oldName}/`)) {
            throw createEINVAL('rename', oldPath);
          }
        } else {
          if (this.#isDirectory(newName)) throw createEISDIR('rename', newPath);
          entries = [{ oldName, newName, entry }];
        }
        if (oldName === newName) return;
        this.#validateParentDirectories(newName, 'rename', newPath);

        for (let i = 0; i < entries.length; i++) {
          const item = entries[i];
          item.entry ??= await this.#getEntry(item.oldName);
          await this.#source.add(
            item.newName, await item.entry.content(), renameOptions(item.entry));
        }
        for (let i = 0; i < entries.length; i++) {
          await this.#source.delete(entries[i].oldName);
        }
      }
      renameSync(oldPath, newPath) {
        if (this.readonly) throw createEROFS('rename', oldPath);
        const oldName = normalize(oldPath);
        const newName = normalize(newPath);
        const entry = this.#getEntrySync(oldName);
        let entries;
        if (entry === null) {
          entries = getDirectoryRenames(this.#source, oldName, newName);
          if (entries.length === 0) throw createENOENT('rename', oldPath);
          if (StringPrototypeStartsWith(newName, `${oldName}/`)) {
            throw createEINVAL('rename', oldPath);
          }
        } else {
          if (this.#isDirectory(newName)) throw createEISDIR('rename', newPath);
          entries = [{ oldName, newName, entry }];
        }
        if (oldName === newName) return;
        this.#validateParentDirectories(newName, 'rename', newPath);

        for (let i = 0; i < entries.length; i++) {
          const item = entries[i];
          item.entry ??= this.#getEntrySync(item.oldName);
          this.#source.addSync(
            item.newName, item.entry.contentSync(), renameOptions(item.entry));
        }
        for (let i = 0; i < entries.length; i++) {
          this.#deleteEntrySync(entries[i].oldName);
        }
      }

      async close() {
        if (typeof this.#source.close === 'function') await this.#source.close();
      }

      closeSync() {
        if (typeof this.#source.closeSync === 'function') this.#source.closeSync();
      }
    }

    ZipProvider.prototype[SymbolAsyncDispose] = ZipProvider.prototype.close;
    ZipProvider.prototype[SymbolDispose] = ZipProvider.prototype.closeSync;

    module.exports = {
      ZipProvider,
    };
  },

  "internal/vfs/provider_registry": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeUnshift,
    } = primordials;
    const {
      validateFunction,
      validateObject,
      validateString,
    } = require('internal/validators');

    let pendingZipFile = null;
    const providers = [
      {
        name: 'zip',
        canHandle(resolvedPath, stats) {
          if (!stats.isFile()) return false;
          const { ZipFile } = require('internal/zip');
          try {
            pendingZipFile = ZipFile.openSync(resolvedPath);
            return true;
          } catch {
            pendingZipFile = null;
            return false;
          }
        },
        create(resolvedPath) {
          const { ZipFile } = require('internal/zip');
          const { ZipProvider } = require('internal/vfs/providers/ziparchive');
          const source = pendingZipFile ?? ZipFile.openSync(resolvedPath);
          pendingZipFile = null;
          return new ZipProvider(source);
        },
      },
      {
        name: 'dir',
        canHandle(resolvedPath, stats) { return stats.isDirectory(); },
        create(resolvedPath) {
          const { RealFSProvider } = require('internal/vfs/providers/real');
          return new RealFSProvider(resolvedPath);
        },
      },
    ];

    function registerProvider(entry) {
      validateObject(entry, 'entry');
      validateString(entry.name, 'entry.name');
      validateFunction(entry.canHandle, 'entry.canHandle');
      validateFunction(entry.create, 'entry.create');
      ArrayPrototypeUnshift(providers, {
        name: entry.name,
        canHandle: entry.canHandle,
        create: entry.create,
      });
    }

    function selectProvider(resolvedPath, stats) {
      for (let i = 0; i < providers.length; i++) {
        if (providers[i].canHandle(resolvedPath, stats)) {
          return providers[i].create(resolvedPath, stats);
        }
      }
      return null;
    }

    module.exports = {
      registerProvider,
      selectProvider,
    };
  },

  "internal/vfs/file_system": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      MathRandom,
      ObjectFreeze,
      StringPrototypeLastIndexOf,
      StringPrototypeSlice,
      StringPrototypeStartsWith,
      Symbol,
      SymbolDispose,
    } = primordials;

    const {
      codes: {
        ERR_INVALID_STATE,
      },
    } = require('internal/errors');
    const { validateBoolean } = require('internal/validators');
    const { MemoryProvider } = require('internal/vfs/providers/memory');
    const path = require('path');
    const { posix: pathPosix, resolve: resolvePath, sep, toNamespacedPath } = path;
    const { join: joinPath } = pathPosix;
    const {
      getLayerRoot,
      getRelativePath,
      getVfsRoot,
    } = require('internal/vfs/router');
    const {
      openVirtualFd,
      getVirtualFd,
      closeVirtualFd,
    } = require('internal/vfs/fd');
    const {
      createENOENT,
      createEBADF,
      createEBUSY,
      createEISDIR,
    } = require('internal/vfs/errors');
    const { VirtualReadStream, VirtualWriteStream } = require('internal/vfs/streams');
    const { VirtualDir } = require('internal/vfs/dir');
    const { emitExperimentalWarning, kEmptyObject } = require('internal/util');
    let debug = require('internal/util/debuglog').debuglog('vfs', (fn) => {
      debug = fn;
    });

    const kProvider = Symbol('kProvider');
    const kMountPoint = Symbol('kMountPoint');

    const kNormalizedMountPoint = Symbol('kNormalizedMountPoint');
    const kMounted = Symbol('kMounted');
    const kPromises = Symbol('kPromises');
    const kLayerId = Symbol('kLayerId');
    const kReservedRoot = Symbol('kReservedRoot');
    const kLoadLayer = Symbol('kLoadLayer');

    const kLoadLayerId = 0;
    let nextLayerId = kLoadLayerId + 1;

    function normalizeMountedPath(inputPath) {
      return toNamespacedPath(resolvePath(inputPath));
    }

    const kTempChars =
      'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789';

    function randomSuffix() {
      let suffix = '';
      for (let i = 0; i < 6; i++) {
        suffix += kTempChars[(MathRandom() * kTempChars.length) | 0];
      }
      return suffix;
    }

    function checkNotRoot(providerPath, syscall, path) {
      if (providerPath === '/') throw createEBUSY(syscall, path);
    }

    let registerVFS;
    let deregisterVFS;

    function loadVfsSetup() {
      if (!registerVFS) {
        const setup = require('internal/vfs/setup');
        registerVFS = setup.registerVFS;
        deregisterVFS = setup.deregisterVFS;
      }
    }

    class VirtualFileSystem {

      constructor(providerOrOptions, options = kEmptyObject) {
        let provider = null;
        if (providerOrOptions !== undefined && providerOrOptions !== null) {
          if (typeof providerOrOptions.openSync === 'function') {
            provider = providerOrOptions;
          } else if (typeof providerOrOptions === 'object') {
            options = providerOrOptions;
            provider = null;
          }
        }

        if (options.emitExperimentalWarning !== undefined) {
          validateBoolean(options.emitExperimentalWarning, 'options.emitExperimentalWarning');
        }

        if (options.emitExperimentalWarning !== false) {
          emitExperimentalWarning('VirtualFileSystem');
        }

        this[kProvider] = provider ?? new MemoryProvider();
        this[kPromises] = null;
        if (options[kReservedRoot] === true) {

          const root = getVfsRoot();
          this[kMountPoint] = root;
          this[kNormalizedMountPoint] = normalizeMountedPath(root);
          this[kMounted] = true;
          this[kLayerId] = -1;
          return;
        }
        this[kMountPoint] = null;
        this[kNormalizedMountPoint] = null;
        this[kMounted] = false;
        this[kLayerId] = options[kLoadLayer] === true ? kLoadLayerId : nextLayerId++;
      }

      get provider() {
        return this[kProvider];
      }

      get mountPoint() {
        return this[kMountPoint];
      }

      get mountPointURL() {
        if (this[kMountPoint] === null) return null;
        const { pathToFileURL } = require('internal/url');
        return pathToFileURL(this[kMountPoint]).href;
      }

      get mounted() {
        return this[kMounted];
      }

      get readonly() {
        return this[kProvider].readonly;
      }

      mount() {
        if (this[kMounted]) {
          throw new ERR_INVALID_STATE('VFS is already mounted');
        }
        const mountPoint = getLayerRoot(this[kLayerId]);
        this[kMountPoint] = mountPoint;
        this[kNormalizedMountPoint] = normalizeMountedPath(mountPoint);
        this[kMounted] = true;
        debug('mount %s', mountPoint);
        loadVfsSetup();
        registerVFS(this);
        return mountPoint;
      }

      unmount() {
        debug('unmount %s', this[kMountPoint]);
        loadVfsSetup();
        deregisterVFS(this);
        this[kMountPoint] = null;
        this[kNormalizedMountPoint] = null;
        this[kMounted] = false;
      }

      [SymbolDispose]() {
        if (this[kMounted]) {
          this.unmount();
        }
      }

      shouldHandleNormalized(normalizedInput) {
        const mountPoint = this[kNormalizedMountPoint];
        if (mountPoint === null) return false;
        if (normalizedInput === mountPoint) return true;
        return StringPrototypeStartsWith(normalizedInput, mountPoint + sep);
      }

      #toProviderPath(inputPath) {
        const mountPoint = this[kNormalizedMountPoint];
        if (mountPoint !== null) {
          const resolved = normalizeMountedPath(inputPath);
          if (!this.shouldHandleNormalized(resolved)) {
            throw createENOENT('open', inputPath);
          }
          return getRelativePath(resolved, mountPoint);
        }
        return pathPosix.normalize(inputPath);
      }

      #toMountedPath(providerPath) {
        if (this[kMounted] && this[kMountPoint]) {

          if (providerPath === '/') return this[kMountPoint];
          return path.join(this[kMountPoint], providerPath);
        }
        return providerPath;
      }

      existsSync(filePath) {
        try {
          const providerPath = this.#toProviderPath(filePath);
          return this[kProvider].existsSync(providerPath);
        } catch {
          return false;
        }
      }

      statSync(filePath, options) {
        const providerPath = this.#toProviderPath(filePath);
        return this[kProvider].statSync(providerPath, options);
      }

      lstatSync(filePath, options) {
        const providerPath = this.#toProviderPath(filePath);
        return this[kProvider].lstatSync(providerPath, options);
      }

      readFileSync(filePath, options) {
        const providerPath = this.#toProviderPath(filePath);
        return this[kProvider].readFileSync(providerPath, options);
      }

      writeFileSync(filePath, data, options) {
        const providerPath = this.#toProviderPath(filePath);
        this[kProvider].writeFileSync(providerPath, data, options);
      }

      appendFileSync(filePath, data, options) {
        const providerPath = this.#toProviderPath(filePath);
        this[kProvider].appendFileSync(providerPath, data, options);
      }

      readdirSync(dirPath, options) {
        const providerPath = this.#toProviderPath(dirPath);
        const result = this[kProvider].readdirSync(providerPath, options);
        return this.#toMountedDirents(dirPath, result, options);
      }

      #toMountedDirents(dirPath, result, options) {
        if (options?.withFileTypes !== true) return result;
        const recursive = options?.recursive === true;

        const join = this[kMounted] ? path.join : joinPath;
        for (let i = 0; i < result.length; i++) {
          const dirent = result[i];
          dirent.parentPath = dirPath;
          if (recursive) {

            const slashIdx = StringPrototypeLastIndexOf(dirent.name, '/');
            if (slashIdx !== -1) {
              const subdir = StringPrototypeSlice(dirent.name, 0, slashIdx);
              dirent.parentPath = join(dirPath, subdir);
              dirent.name = StringPrototypeSlice(dirent.name, slashIdx + 1);
            }
          }
        }
        return result;
      }

      mkdirSync(dirPath, options) {
        const providerPath = this.#toProviderPath(dirPath);
        const created = this[kProvider].mkdirSync(providerPath, options);
        return created === undefined ? undefined : this.#toMountedPath(created);
      }

      rmdirSync(dirPath) {
        const providerPath = this.#toProviderPath(dirPath);
        checkNotRoot(providerPath, 'rmdir', dirPath);
        this[kProvider].rmdirSync(providerPath);
      }

      unlinkSync(filePath) {
        const providerPath = this.#toProviderPath(filePath);
        this[kProvider].unlinkSync(providerPath);
      }

      renameSync(oldPath, newPath) {
        const oldProviderPath = this.#toProviderPath(oldPath);
        const newProviderPath = this.#toProviderPath(newPath);
        checkNotRoot(oldProviderPath, 'rename', oldPath);
        checkNotRoot(newProviderPath, 'rename', newPath);
        this[kProvider].renameSync(oldProviderPath, newProviderPath);
      }

      copyFileSync(src, dest, mode) {
        const srcProviderPath = this.#toProviderPath(src);
        const destProviderPath = this.#toProviderPath(dest);
        this[kProvider].copyFileSync(srcProviderPath, destProviderPath, mode);
      }

      realpathSync(filePath, options) {
        const providerPath = this.#toProviderPath(filePath);
        const realProviderPath = this[kProvider].realpathSync(providerPath, options);
        return this.#toMountedPath(realProviderPath);
      }

      readlinkSync(linkPath, options) {
        const providerPath = this.#toProviderPath(linkPath);
        return this[kProvider].readlinkSync(providerPath, options);
      }

      symlinkSync(target, path, type) {
        const providerPath = this.#toProviderPath(path);
        this[kProvider].symlinkSync(target, providerPath, type);
      }

      accessSync(filePath, mode) {
        const providerPath = this.#toProviderPath(filePath);
        this[kProvider].accessSync(providerPath, mode);
      }

      rmSync(filePath, options) {
        const recursive = options?.recursive === true;
        const force = options?.force === true;

        let stats;
        try {
          stats = this.lstatSync(filePath);
        } catch (err) {
          if (force && err?.code === 'ENOENT') return;
          throw err;
        }

        if (stats.isSymbolicLink()) {
          this.unlinkSync(filePath);
          return;
        }

        if (stats.isDirectory()) {
          if (!recursive) {
            throw createEISDIR('rm', filePath);
          }
          const entries = this.readdirSync(filePath);
          for (let i = 0; i < entries.length; i++) {
            this.rmSync(joinPath(filePath, entries[i]), options);
          }
          this.rmdirSync(filePath);
        } else {
          this.unlinkSync(filePath);
        }
      }

      truncateSync(filePath, len = 0) {
        if (len < 0) len = 0;
        const providerPath = this.#toProviderPath(filePath);
        const handle = this[kProvider].openSync(providerPath, 'r+');
        try {
          handle.truncateSync(len);
        } finally {
          handle.closeSync();
        }
      }

      ftruncateSync(fd, len = 0) {
        const vfd = getVirtualFd(fd);
        if (!vfd) {
          throw createEBADF('ftruncate');
        }
        vfd.entry.truncateSync(len);
      }

      linkSync(existingPath, newPath) {
        const existingProviderPath = this.#toProviderPath(existingPath);
        const newProviderPath = this.#toProviderPath(newPath);
        this[kProvider].linkSync(existingProviderPath, newProviderPath);
      }

      chmodSync(filePath, mode) {
        const providerPath = this.#toProviderPath(filePath);
        this[kProvider].chmodSync(providerPath, mode);
      }

      chownSync(filePath, uid, gid) {
        const providerPath = this.#toProviderPath(filePath);
        this[kProvider].chownSync(providerPath, uid, gid);
      }

      lchownSync(filePath, uid, gid) {
        const providerPath = this.#toProviderPath(filePath);
        this[kProvider].lchownSync(providerPath, uid, gid);
      }

      utimesSync(filePath, atime, mtime) {
        const providerPath = this.#toProviderPath(filePath);
        this[kProvider].utimesSync(providerPath, atime, mtime);
      }

      lutimesSync(filePath, atime, mtime) {
        const providerPath = this.#toProviderPath(filePath);
        this[kProvider].lutimesSync(providerPath, atime, mtime);
      }

      mkdtempSync(prefix) {
        const dirPath = this.#toProviderPrefix(prefix) + randomSuffix();
        this[kProvider].mkdirSync(dirPath);
        return this.#toMountedPath(dirPath);
      }

      #toProviderPrefix(prefix) {
        const last = prefix[prefix.length - 1];
        const trailing = last === '/' || last === sep;
        const providerPrefix = this.#toProviderPath(prefix);
        if (!trailing) return providerPrefix;
        return providerPrefix === '/' ? '/' : `${providerPrefix}/`;
      }

      opendirSync(dirPath, options) {
        const entries = this.readdirSync(dirPath, {
          withFileTypes: true,
          recursive: options?.recursive,
        });
        return new VirtualDir(dirPath, entries);
      }

      openAsBlob(filePath, options) {
        const { Blob } = require('buffer');
        const providerPath = this.#toProviderPath(filePath);
        const content = this[kProvider].readFileSync(providerPath);
        const type = options?.type || '';
        return new Blob([content], { type });
      }

      openSync(filePath, flags = 'r', mode) {
        const providerPath = this.#toProviderPath(filePath);
        const handle = this[kProvider].openSync(providerPath, flags, mode);
        return openVirtualFd(handle);
      }

      closeSync(fd) {
        const vfd = getVirtualFd(fd);
        if (!vfd) {
          throw createEBADF('close');
        }
        vfd.entry.closeSync();
        closeVirtualFd(fd);
      }

      readSync(fd, buffer, offset, length, position) {
        const vfd = getVirtualFd(fd);
        if (!vfd) {
          throw createEBADF('read');
        }
        return vfd.entry.readSync(buffer, offset, length, position);
      }

      writeSync(fd, buffer, offset, length, position) {
        const vfd = getVirtualFd(fd);
        if (!vfd) {
          throw createEBADF('write');
        }
        return vfd.entry.writeSync(buffer, offset, length, position);
      }

      fstatSync(fd, options) {
        const vfd = getVirtualFd(fd);
        if (!vfd) {
          throw createEBADF('fstat');
        }
        return vfd.entry.statSync(options);
      }

      readFile(filePath, options, callback) {
        if (typeof options === 'function') {
          callback = options;
          options = undefined;
        }

        this[kProvider].readFile(this.#toProviderPath(filePath), options)
          .then((data) => callback(null, data), (err) => callback(err));
      }

      writeFile(filePath, data, options, callback) {
        if (typeof options === 'function') {
          callback = options;
          options = undefined;
        }

        this[kProvider].writeFile(this.#toProviderPath(filePath), data, options)
          .then(() => callback(null), (err) => callback(err));
      }

      stat(filePath, options, callback) {
        if (typeof options === 'function') {
          callback = options;
          options = undefined;
        }

        this[kProvider].stat(this.#toProviderPath(filePath), options)
          .then((stats) => callback(null, stats), (err) => callback(err));
      }

      lstat(filePath, options, callback) {
        if (typeof options === 'function') {
          callback = options;
          options = undefined;
        }

        this[kProvider].lstat(this.#toProviderPath(filePath), options)
          .then((stats) => callback(null, stats), (err) => callback(err));
      }

      readdir(dirPath, options, callback) {
        if (typeof options === 'function') {
          callback = options;
          options = undefined;
        }

        this[kProvider].readdir(this.#toProviderPath(dirPath), options)
          .then((entries) => callback(null, this.#toMountedDirents(dirPath, entries, options)),
                (err) => callback(err));
      }

      realpath(filePath, options, callback) {
        if (typeof options === 'function') {
          callback = options;
          options = undefined;
        }

        this[kProvider].realpath(this.#toProviderPath(filePath), options)
          .then((realPath) => callback(null, this.#toMountedPath(realPath)),
                (err) => callback(err));
      }

      readlink(linkPath, options, callback) {
        if (typeof options === 'function') {
          callback = options;
          options = undefined;
        }

        this[kProvider].readlink(this.#toProviderPath(linkPath), options)
          .then((target) => callback(null, target), (err) => callback(err));
      }

      access(filePath, mode, callback) {
        if (typeof mode === 'function') {
          callback = mode;
          mode = undefined;
        }

        this[kProvider].access(this.#toProviderPath(filePath), mode)
          .then(() => callback(null), (err) => callback(err));
      }

      open(filePath, flags, mode, callback) {
        if (typeof flags === 'function') {
          callback = flags;
          flags = 'r';
          mode = undefined;
        } else if (typeof mode === 'function') {
          callback = mode;
          mode = undefined;
        }

        const providerPath = this.#toProviderPath(filePath);
        this[kProvider].open(providerPath, flags, mode)
          .then((handle) => {
            const fd = openVirtualFd(handle);
            callback(null, fd);
          }, (err) => callback(err));
      }

      close(fd, callback) {
        const vfd = getVirtualFd(fd);
        if (!vfd) {
          process.nextTick(callback, createEBADF('close'));
          return;
        }

        vfd.entry.close()
          .then(() => {
            closeVirtualFd(fd);
            callback(null);
          }, (err) => callback(err));
      }

      read(fd, buffer, offset, length, position, callback) {
        const vfd = getVirtualFd(fd);
        if (!vfd) {
          process.nextTick(callback, createEBADF('read'));
          return;
        }

        vfd.entry.read(buffer, offset, length, position)
          .then(({ bytesRead }) => callback(null, bytesRead, buffer), (err) => callback(err));
      }

      write(fd, buffer, offset, length, position, callback) {
        const vfd = getVirtualFd(fd);
        if (!vfd) {
          process.nextTick(callback, createEBADF('write'));
          return;
        }

        vfd.entry.write(buffer, offset, length, position)
          .then(({ bytesWritten }) => callback(null, bytesWritten, buffer), (err) => callback(err));
      }

      rm(filePath, options, callback) {
        if (typeof options === 'function') {
          callback = options;
          options = undefined;
        }
        try {
          this.rmSync(filePath, options);
          process.nextTick(callback, null);
        } catch (err) {
          process.nextTick(callback, err);
        }
      }

      fstat(fd, options, callback) {
        if (typeof options === 'function') {
          callback = options;
          options = undefined;
        }

        const vfd = getVirtualFd(fd);
        if (!vfd) {
          process.nextTick(callback, createEBADF('fstat'));
          return;
        }

        vfd.entry.stat(options)
          .then((stats) => callback(null, stats), (err) => callback(err));
      }

      truncate(filePath, len, callback) {
        if (typeof len === 'function') {
          callback = len;
          len = 0;
        }
        try {
          this.truncateSync(filePath, len);
          process.nextTick(callback, null);
        } catch (err) {
          process.nextTick(callback, err);
        }
      }

      ftruncate(fd, len, callback) {
        if (typeof len === 'function') {
          callback = len;
          len = 0;
        }
        try {
          this.ftruncateSync(fd, len);
          process.nextTick(callback, null);
        } catch (err) {
          process.nextTick(callback, err);
        }
      }

      link(existingPath, newPath, callback) {
        try {
          this.linkSync(existingPath, newPath);
          process.nextTick(callback, null);
        } catch (err) {
          process.nextTick(callback, err);
        }
      }

      mkdtemp(prefix, options, callback) {
        if (typeof options === 'function') {
          callback = options;
          options = undefined;
        }
        try {
          const dirPath = this.mkdtempSync(prefix);
          process.nextTick(callback, null, dirPath);
        } catch (err) {
          process.nextTick(callback, err);
        }
      }

      opendir(dirPath, options, callback) {
        if (typeof options === 'function') {
          callback = options;
          options = undefined;
        }
        try {
          const dir = this.opendirSync(dirPath, options);
          process.nextTick(callback, null, dir);
        } catch (err) {
          process.nextTick(callback, err);
        }
      }

      createReadStream(filePath, options) {
        return new VirtualReadStream(this, filePath, options);
      }

      createWriteStream(filePath, options) {
        return new VirtualWriteStream(this, filePath, options);
      }

      watch(filePath, options, listener) {
        if (typeof options === 'function') {
          listener = options;
          options = {};
        }

        const providerPath = this.#toProviderPath(filePath);
        const watcher = this[kProvider].watch(providerPath, options);

        if (listener) {
          watcher.on('change', listener);
        }

        return watcher;
      }

      watchFile(filePath, options, listener) {
        if (typeof options === 'function') {
          listener = options;
          options = {};
        }

        const providerPath = this.#toProviderPath(filePath);
        return this[kProvider].watchFile(providerPath, options, listener);
      }

      unwatchFile(filePath, listener) {
        const providerPath = this.#toProviderPath(filePath);
        this[kProvider].unwatchFile(providerPath, listener);
      }

      get promises() {
        if (this[kPromises] === null) {
          this[kPromises] = this.#createPromisesAPI();
        }
        return this[kPromises];
      }

      #createPromisesAPI() {
        const provider = this[kProvider];

        const toProviderPath = (p) => this.#toProviderPath(p);
        const toProviderPrefix = (p) => this.#toProviderPrefix(p);
        const toMountedPath = (p) => this.#toMountedPath(p);
        const toMountedDirents = (p, result, options) =>
          this.#toMountedDirents(p, result, options);

        return ObjectFreeze({
          async readFile(filePath, options) {
            const providerPath = toProviderPath(filePath);
            return provider.readFile(providerPath, options);
          },

          async writeFile(filePath, data, options) {
            const providerPath = toProviderPath(filePath);
            return provider.writeFile(providerPath, data, options);
          },

          async appendFile(filePath, data, options) {
            const providerPath = toProviderPath(filePath);
            return provider.appendFile(providerPath, data, options);
          },

          async stat(filePath, options) {
            const providerPath = toProviderPath(filePath);
            return provider.stat(providerPath, options);
          },

          async lstat(filePath, options) {
            const providerPath = toProviderPath(filePath);
            return provider.lstat(providerPath, options);
          },

          async readdir(dirPath, options) {
            const providerPath = toProviderPath(dirPath);
            const result = await provider.readdir(providerPath, options);
            return toMountedDirents(dirPath, result, options);
          },

          async mkdir(dirPath, options) {
            const providerPath = toProviderPath(dirPath);
            const created = await provider.mkdir(providerPath, options);
            return created === undefined ? undefined : toMountedPath(created);
          },

          async rmdir(dirPath) {
            const providerPath = toProviderPath(dirPath);
            checkNotRoot(providerPath, 'rmdir', dirPath);
            return provider.rmdir(providerPath);
          },

          async unlink(filePath) {
            const providerPath = toProviderPath(filePath);
            return provider.unlink(providerPath);
          },

          async rename(oldPath, newPath) {
            const oldProviderPath = toProviderPath(oldPath);
            const newProviderPath = toProviderPath(newPath);
            checkNotRoot(oldProviderPath, 'rename', oldPath);
            checkNotRoot(newProviderPath, 'rename', newPath);
            return provider.rename(oldProviderPath, newProviderPath);
          },

          async copyFile(src, dest, mode) {
            const srcProviderPath = toProviderPath(src);
            const destProviderPath = toProviderPath(dest);
            return provider.copyFile(srcProviderPath, destProviderPath, mode);
          },

          async realpath(filePath, options) {
            const providerPath = toProviderPath(filePath);
            return toMountedPath(await provider.realpath(providerPath, options));
          },

          async readlink(linkPath, options) {
            const providerPath = toProviderPath(linkPath);
            return provider.readlink(providerPath, options);
          },

          async symlink(target, path, type) {
            const providerPath = toProviderPath(path);
            return provider.symlink(target, providerPath, type);
          },

          async access(filePath, mode) {
            const providerPath = toProviderPath(filePath);
            return provider.access(providerPath, mode);
          },

          async rm(filePath, options) {
            const recursive = options?.recursive === true;
            const force = options?.force === true;

            let stats;
            try {
              stats = await provider.lstat(toProviderPath(filePath));
            } catch (err) {
              if (force && err?.code === 'ENOENT') return;
              throw err;
            }

            if (stats.isSymbolicLink()) {
              await provider.unlink(toProviderPath(filePath));
              return;
            }

            if (stats.isDirectory()) {
              if (!recursive) {
                throw createEISDIR('rm', filePath);
              }
              const entries = await provider.readdir(toProviderPath(filePath));
              for (let i = 0; i < entries.length; i++) {
                await this.rm(joinPath(filePath, entries[i]), options);
              }
              await this.rmdir(filePath);
            } else {
              await provider.unlink(toProviderPath(filePath));
            }
          },

          async truncate(filePath, len = 0) {
            const providerPath = toProviderPath(filePath);
            const handle = await provider.open(providerPath, 'r+');
            try {
              await handle.truncate(len);
            } finally {
              await handle.close();
            }
          },

          async link(existingPath, newPath) {
            const existingProviderPath = toProviderPath(existingPath);
            const newProviderPath = toProviderPath(newPath);
            return provider.link(existingProviderPath, newProviderPath);
          },

          async mkdtemp(prefix) {
            const dirPath = toProviderPrefix(prefix) + randomSuffix();
            await provider.mkdir(dirPath);
            return toMountedPath(dirPath);
          },

          async chmod(filePath, mode) {
            const providerPath = toProviderPath(filePath);
            provider.chmodSync(providerPath, mode);
          },

          async chown(filePath, uid, gid) {
            const providerPath = toProviderPath(filePath);
            provider.chownSync(providerPath, uid, gid);
          },

          async lchown(filePath, uid, gid) {
            const providerPath = toProviderPath(filePath);
            provider.lchownSync(providerPath, uid, gid);
          },

          async utimes(filePath, atime, mtime) {
            const providerPath = toProviderPath(filePath);
            provider.utimesSync(providerPath, atime, mtime);
          },

          async lutimes(filePath, atime, mtime) {
            const providerPath = toProviderPath(filePath);
            provider.lutimesSync(providerPath, atime, mtime);
          },

          async open(filePath, flags, mode) {
            const providerPath = toProviderPath(filePath);
            const handle = provider.openSync(providerPath, flags, mode);
            return openVirtualFd(handle);
          },

          async lchmod(filePath, mode) {
            const providerPath = toProviderPath(filePath);
            provider.lchmodSync(providerPath, mode);
          },

          watch(filePath, options) {
            const providerPath = toProviderPath(filePath);
            return provider.watchAsync(providerPath, options);
          },
        });
      }
    }

    module.exports = {
      VirtualFileSystem,
      kLayerId,
      kLoadLayer,
      kReservedRoot,
      normalizeMountedPath,
    };
  },

  "internal/vfs/setup": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeForEach,
      MapPrototypeForEach,
      ObjectKeys,
      PromiseResolve,
      SafeMap,
      String,
      StringPrototypeEndsWith,
      StringPrototypeStartsWith,
    } = primordials;

    const { Buffer } = require('buffer');
    const { isArrayBufferView } = require('internal/util/types');
    const { dirname, join, sep } = require('path');
    const { fileURLToPath, pathToFileURL, URL } = require('internal/url');
    const { kEmptyObject } = require('internal/util');
    const { validateObject } = require('internal/validators');
    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_STATE,
        ERR_MODULE_NOT_FOUND,
      },
    } = require('internal/errors');
    const { createENOENT, createEROFS, createEXDEV } = require('internal/vfs/errors');
    const {
      VirtualFileSystem,
      kLayerId,
      kReservedRoot,
      normalizeMountedPath,
    } = require('internal/vfs/file_system');
    const {
      getLayerIdFromPath,
      getNormalizedVfsRoot,
    } = require('internal/vfs/router');
    const { ReservedRootProvider } = require('internal/vfs/root');
    const { getVirtualFd, closeVirtualFd, createVfsFileHandle } = require('internal/vfs/fd');
    const { assertEncoding, setVfsHandlers } = require('internal/fs/utils');
    const permission = require('internal/process/permission');
    const { getOptionValue } = require('internal/options');
    const nativeModulesBinding = internalBinding('modules');
    const { UV_ENOENT } = internalBinding('uv');
    let debug = require('internal/util/debuglog').debuglog('vfs', (fn) => {
      debug = fn;
    });

    function toPathStr(pathOrUrl) {
      if (typeof pathOrUrl === 'string') return pathOrUrl;
      if (pathOrUrl instanceof URL) return fileURLToPath(pathOrUrl);
      if (Buffer.isBuffer(pathOrUrl)) return pathOrUrl.toString();
      return null;
    }

    function noopFdSync(fd) {
      if (getVirtualFd(fd)) return true;
      return undefined;
    }

    const noopFdPromise = PromiseResolve(true);
    function noopFd(fd) {
      if (getVirtualFd(fd)) return noopFdPromise;
      return undefined;
    }

    function toWriteBuffer(data, options) {
      if (Buffer.isBuffer(data)) return data;
      if (isArrayBufferView(data)) {
        return Buffer.from(data.buffer, data.byteOffset, data.byteLength);
      }
      const encoding = typeof options === 'string' ? options : options?.encoding;
      return Buffer.from(data, encoding || 'utf8');
    }

    function writeFileSyncFd(fd, data, options) {
      const vfd = getVirtualFd(fd);
      if (vfd === undefined) return undefined;

      const buffer = toWriteBuffer(data, options);
      let offset = 0;
      let length = buffer.byteLength;
      while (length > 0) {
        const written = vfd.entry.writeSync(buffer, offset, length, null);
        offset += written;
        length -= written;
      }

      return true;
    }

    const activeVFSLayers = new SafeMap();

    let rootVFS = null;

    let hooksInstalled = false;
    let vfsHandlerObj;

    let normalizedVfsRoot = null;
    let normalizedVfsRootPrefix = null;

    function registerVFS(vfs) {
      if (permission.isEnabled() && !getOptionValue('--allow-fs-vfs')) {
        throw new ERR_INVALID_STATE(
          'VFS cannot be used when the permission model is enabled. ' +
          'Use --allow-fs-vfs to allow it.',
        );
      }
      if (activeVFSLayers.has(vfs[kLayerId])) return;
      activeVFSLayers.set(vfs[kLayerId], vfs);
      debug('register layer=%d mount=%s active=%d',
            vfs[kLayerId], vfs.mountPoint, activeVFSLayers.size);
      if (!hooksInstalled) {
        installHooks();
      }
    }

    function deregisterVFS(vfs) {
      if (!activeVFSLayers.delete(vfs[kLayerId])) return;
      debug('deregister layer=%d active=%d', vfs[kLayerId], activeVFSLayers.size);
      purgeLoaderCachesForVFS(vfs);
      if (activeVFSLayers.size === 0) {
        uninstallHooks();
      }
    }

    function findVFSOrRoot(inputPath) {
      const normalized = normalizeMountedPath(inputPath);
      if (normalized !== normalizedVfsRoot &&
          !StringPrototypeStartsWith(normalized, normalizedVfsRootPrefix)) {
        return null;
      }
      const layerId = getLayerIdFromPath(normalized);
      const vfs = layerId === -1 ? undefined : activeVFSLayers.get(layerId);
      if (vfs === undefined || !vfs.shouldHandleNormalized(normalized)) {
        return { vfs: null, normalized };
      }
      return { vfs, normalized };
    }

    function findVFS(inputPath) {
      const r = findVFSOrRoot(inputPath);
      if (r === null) return null;
      if (r.vfs === null) r.vfs = rootVFS;
      return r;
    }

    function purgeLoaderCachesForVFS(vfs) {
      const mountPoint = vfs.mountPoint;

      const cjsLoader = require('internal/modules/cjs/loader');
      cjsLoader.purgeModuleCachesForPrefix(mountPoint);

      const helpers = require('internal/modules/helpers');
      helpers.purgeRealpathCacheForPrefix(mountPoint);

      const pkgReader = require('internal/modules/package_json_reader');
      pkgReader.purgePackageJSONCacheForPrefix(mountPoint);

      const esmLoader = require('internal/modules/esm/loader');
      if (esmLoader.isCascadedLoaderInitialized()) {
        const loader = esmLoader.getOrInitializeCascadedLoader();
        const loadCache = loader.loadCache;
        const mountURL = pathToFileURL(mountPoint).href;
        const mountURLPrefix = mountURL + '/';

        if (loadCache && typeof loadCache.delete === 'function') {
          MapPrototypeForEach(loadCache, (variants, url) => {
            if (typeof url === 'string' &&
                (url === mountURL ||
                 StringPrototypeStartsWith(url, mountURLPrefix)) &&
                variants) {
              ArrayPrototypeForEach(ObjectKeys(variants), (type) => {
                loadCache.delete(url, type);
              });
            }
          });
        }
      }
    }

    function vfsStat(vfs, filePath) {
      try {
        const stats = vfs.statSync(filePath);
        if (stats.isDirectory()) return 1;
        return 0;
      } catch (err) {
        if (typeof err?.errno === 'number') return err.errno;
        throw err;
      }
    }

    function findVFSForStat(filename) {
      const r = findVFS(filename);
      if (r === null) return null;
      return { vfs: r.vfs, result: vfsStat(r.vfs, filename) };
    }

    function readVFS(vfs, filename, options) {
      try {
        return vfs.readFileSync(filename, options);
      } catch (e) {
        const code = e?.code;
        if (code === 'ENOENT' || code === 'EISDIR') {
          throw createENOENT('open', filename);
        }
        throw e;
      }
    }

    function findVFSPackageJSON(vfs, startPath, normalizedStart) {
      let currentDir = dirname(startPath);
      let currentNorm = dirname(normalizedStart);
      let lastDir;
      let sentinel = join(currentDir, 'package.json');
      while (currentDir !== lastDir) {
        if (StringPrototypeEndsWith(currentDir, '/node_modules') ||
            StringPrototypeEndsWith(currentDir, '\\node_modules')) {
          break;
        }
        if (!vfs.shouldHandleNormalized(currentNorm)) {
          break;
        }
        const pjsonPath = join(currentDir, 'package.json');
        sentinel = pjsonPath;
        if (vfsStat(vfs, pjsonPath) === 0) {
          let content;
          try {
            content = vfs.readFileSync(pjsonPath);
          } catch {
            content = null;
          }
          if (content !== null) {
            const tuple = nativeModulesBinding.parsePackageJSON(
              content, pjsonPath);
            return { vfs, pjsonPath, tuple, sentinel: pjsonPath };
          }
        }
        lastDir = currentDir;
        currentDir = dirname(currentDir);
        currentNorm = dirname(currentNorm);
      }
      return { sentinel };
    }

    function findVFSForExists(filename) {
      const r = findVFS(filename);
      if (r === null) return null;
      return { vfs: r.vfs, exists: r.vfs.existsSync(filename) };
    }

    function findVFSForPath(filename) {
      const r = findVFS(filename);
      if (r === null) return null;
      return { vfs: r.vfs, path: filename };
    }

    function findVFSWith(filename, syscall, fn) {
      const r = findVFS(filename);
      if (r === null) return undefined;
      if (r.vfs.existsSync(filename)) {
        if (fn === undefined) return true;
        return fn(r.vfs, filename);
      }
      throw createENOENT(syscall, filename);
    }

    function vfsRead(path, syscall, fn) {
      const pathStr = toPathStr(path);
      if (pathStr === null) return undefined;
      return findVFSWith(pathStr, syscall, fn);
    }

    function vfsOp(path, fn) {
      const pathStr = toPathStr(path);
      if (pathStr !== null) {
        const r = findVFSForPath(pathStr);
        if (r !== null) return fn(r.vfs, r.path);
      }
      return undefined;
    }

    function vfsOpVoid(path, fn) {
      const pathStr = toPathStr(path);
      if (pathStr !== null) {
        const r = findVFSForPath(pathStr);
        if (r !== null) { fn(r.vfs, r.path); return true; }
      }
      return undefined;
    }

    function checkSameVFS(srcPath, destPath, syscall, srcVfs) {
      if (findVFS(destPath)?.vfs !== srcVfs) {
        throw createEXDEV(syscall, srcPath);
      }
    }

    function rmRootSync(path, options) {
      try {
        rootVFS.lstatSync(path);
      } catch (err) {
        if (options?.force === true && err?.code === 'ENOENT') return;
        throw err;
      }
      throw createEROFS('rm', path);
    }

    function createVfsHandlers() {
      return {
        __proto__: null,

        existsSync(path) {
          const pathStr = toPathStr(path);
          if (pathStr === null) return undefined;
          const r = findVFSForExists(pathStr);
          return r !== null ? r.exists : undefined;
        },
        readFileSync(path, options) {
          if (typeof path === 'number') {
            const vfd = getVirtualFd(path);
            if (vfd) {
              const enc = typeof options === 'string' ? options : options?.encoding;
              if (enc && enc !== 'buffer') assertEncoding(enc);
              return vfd.entry.readFileSync(options);
            }
            return undefined;
          }
          const pathStr = toPathStr(path);
          if (pathStr === null) return undefined;
          const enc = typeof options === 'string' ? options : options?.encoding;
          if (enc && enc !== 'buffer') assertEncoding(enc);
          return findVFSWith(pathStr, 'open', (vfs, n) => vfs.readFileSync(n, options));
        },
        readdirSync(path, options) {
          const result = vfsRead(path, 'scandir', (vfs, n) => vfs.readdirSync(n, options));
          if (result !== undefined && options?.encoding === 'buffer' && !options?.withFileTypes) {
            for (let i = 0; i < result.length; i++) {
              if (typeof result[i] === 'string') result[i] = Buffer.from(result[i]);
            }
          }
          return result;
        },
        lstatSync(path, options) {
          const pathStr = toPathStr(path);
          if (pathStr === null) return undefined;
          const r = findVFS(pathStr);
          if (r === null) return undefined;
          return r.vfs.lstatSync(pathStr, options);
        },
        statSync(path, options) {
          return vfsRead(path, 'stat', (vfs, n) => vfs.statSync(n, options));
        },
        realpathSync(path, options) {
          const result = vfsRead(path, 'realpath', (vfs, n) => vfs.realpathSync(n));
          if (result !== undefined && options?.encoding === 'buffer') {
            return Buffer.from(result);
          }
          return result;
        },
        accessSync(path, mode) {
          const pathStr = toPathStr(path);
          if (pathStr !== null) {
            const r = findVFSForPath(pathStr);
            if (r !== null) {
              if (mode != null && typeof mode !== 'number') {
                throw new ERR_INVALID_ARG_TYPE('mode', 'integer', mode);
              }
              r.vfs.accessSync(r.path, mode);
              return true;
            }
          }
          return undefined;
        },
        readlinkSync(path, options) {
          const pathStr = toPathStr(path);
          if (pathStr === null) return undefined;
          const r = findVFS(pathStr);
          if (r === null) return undefined;
          const result = r.vfs.readlinkSync(pathStr, options);
          if (options?.encoding === 'buffer') return Buffer.from(result);
          return result;
        },
        statfsSync(path, options) {
          const pathStr = toPathStr(path);
          if (pathStr !== null && findVFSWith(pathStr, 'statfs')) {
            if (options?.bigint) {
              return {
                type: 0n, bsize: 4096n, blocks: 0n,
                bfree: 0n, bavail: 0n, files: 0n, ffree: 0n,
              };
            }
            return { type: 0, bsize: 4096, blocks: 0, bfree: 0, bavail: 0, files: 0, ffree: 0 };
          }
          return undefined;
        },

        writeFileSync(path, data, options) {
          if (typeof path === 'number') return writeFileSyncFd(path, data, options);
          return vfsOpVoid(path, (vfs, n) => vfs.writeFileSync(n, data, options));
        },
        appendFileSync(path, data, options) {
          if (typeof path === 'number') return writeFileSyncFd(path, data, options);
          return vfsOpVoid(path, (vfs, n) => vfs.appendFileSync(n, data, options));
        },
        mkdirSync: (path, options) =>
          vfsOp(path, (vfs, n) => ({ result: vfs.mkdirSync(n, options) })),
        rmdirSync: (path) => vfsOpVoid(path, (vfs, n) => vfs.rmdirSync(n)),
        rmSync(path, options) {
          return vfsOpVoid(path, (vfs, n) => {
            if (vfs === rootVFS) rmRootSync(n, options);
            else vfs.rmSync(n, options);
          });
        },
        unlinkSync: (path) => vfsOpVoid(path, (vfs, n) => vfs.unlinkSync(n)),
        renameSync(oldPath, newPath) {
          return vfsOpVoid(oldPath, (vfs, n) => {
            const destStr = toPathStr(newPath);
            checkSameVFS(n, destStr, 'rename', vfs);
            vfs.renameSync(n, destStr);
          });
        },
        copyFileSync(src, dest, mode) {
          return vfsOpVoid(src, (vfs, n) => {
            const destStr = toPathStr(dest);
            checkSameVFS(n, destStr, 'copyfile', vfs);
            vfs.copyFileSync(n, destStr, mode);
          });
        },
        symlinkSync: (target, path, type) =>
          vfsOpVoid(path, (vfs, n) => vfs.symlinkSync(target, n, type)),
        chmodSync: (path, mode) => vfsOpVoid(path, (vfs, n) => vfs.chmodSync(n, mode)),
        chownSync: (path, uid, gid) => vfsOpVoid(path, (vfs, n) => vfs.chownSync(n, uid, gid)),
        lchownSync: (path, uid, gid) => vfsOpVoid(path, (vfs, n) => vfs.lchownSync(n, uid, gid)),
        utimesSync: (path, atime, mtime) =>
          vfsOpVoid(path, (vfs, n) => vfs.utimesSync(n, atime, mtime)),
        lutimesSync: (path, atime, mtime) =>
          vfsOpVoid(path, (vfs, n) => vfs.lutimesSync(n, atime, mtime)),
        truncateSync: (path, len) => vfsOpVoid(path, (vfs, n) => vfs.truncateSync(n, len)),
        linkSync(existingPath, newPath) {
          return vfsOpVoid(existingPath, (vfs, n) => {
            const destStr = toPathStr(newPath);
            checkSameVFS(n, destStr, 'link', vfs);
            vfs.linkSync(n, destStr);
          });
        },
        mkdtempSync(prefix, options) {
          const result = vfsOp(prefix, (vfs, n) => vfs.mkdtempSync(n));
          if (result !== undefined && options?.encoding === 'buffer') {
            return Buffer.from(result);
          }
          return result;
        },
        opendirSync: (path, options) => vfsOp(path, (vfs, n) => vfs.opendirSync(n, options)),
        openAsBlob(path, options) {
          const pathStr = toPathStr(path);
          if (pathStr !== null) {
            const r = findVFS(pathStr);
            if (r !== null && r.vfs.existsSync(pathStr)) {
              return r.vfs.openAsBlob(pathStr, options);
            }
          }
          return undefined;
        },
        openAsBlobSync: (path, options) =>
          vfsRead(path, 'stat', (vfs, n) => vfs.openAsBlob(n, options)),

        openSync: (path, flags, mode) => vfsOp(path, (vfs, n) => vfs.openSync(n, flags, mode)),
        closeSync(fd) {
          const vfd = getVirtualFd(fd);
          if (vfd) { vfd.entry.closeSync(); closeVirtualFd(fd); return true; }
          return undefined;
        },
        readSync(fd, buffer, offset, length, position) {
          const vfd = getVirtualFd(fd);
          if (vfd) return vfd.entry.readSync(buffer, offset, length, position);
          return undefined;
        },
        writeSync(fd, buffer, offset, length, position) {
          const vfd = getVirtualFd(fd);
          if (vfd) return vfd.entry.writeSync(buffer, offset, length, position);
          return undefined;
        },
        fstatSync(fd, options) {
          const vfd = getVirtualFd(fd);
          if (vfd) return vfd.entry.statSync(options);
          return undefined;
        },
        ftruncateSync(fd, len) {
          const vfd = getVirtualFd(fd);
          if (vfd) { vfd.entry.truncateSync(len); return true; }
          return undefined;
        },
        fchmodSync(fd, mode) {
          const vfd = getVirtualFd(fd);
          if (vfd) { vfd.entry.chmodSync(mode); return true; }
          return undefined;
        },
        fchownSync: noopFdSync,
        futimesSync(fd, atime, mtime) {
          const vfd = getVirtualFd(fd);
          if (vfd) { vfd.entry.utimesSync(atime, mtime); return true; }
          return undefined;
        },
        fdatasyncSync: noopFdSync,
        fsyncSync: noopFdSync,
        readvSync(fd, buffers, position) {
          const vfd = getVirtualFd(fd);
          if (!vfd) return undefined;
          let totalRead = 0;
          for (let i = 0; i < buffers.length; i++) {
            const buf = buffers[i];
            const pos = position != null ? position + totalRead : position;
            const bytesRead = vfd.entry.readSync(buf, 0, buf.byteLength, pos);
            totalRead += bytesRead;
            if (bytesRead < buf.byteLength) break;
          }
          return totalRead;
        },
        writevSync(fd, buffers, position) {
          const vfd = getVirtualFd(fd);
          if (!vfd) return undefined;
          let totalWritten = 0;
          for (let i = 0; i < buffers.length; i++) {
            const buf = buffers[i];
            const pos = position != null ? position + totalWritten : position;
            const bytesWritten = vfd.entry.writeSync(buf, 0, buf.byteLength, pos);
            totalWritten += bytesWritten;
            if (bytesWritten < buf.byteLength) break;
          }
          return totalWritten;
        },

        close(fd) {
          const vfd = getVirtualFd(fd);
          if (!vfd) return undefined;
          return vfd.entry.close().then(() => { closeVirtualFd(fd); return true; });
        },
        read(fd, buffer, offset, length, position) {
          const vfd = getVirtualFd(fd);
          if (!vfd) return undefined;
          return vfd.entry.read(buffer, offset, length, position)
            .then(({ bytesRead }) => bytesRead);
        },
        write(fd, buffer, offset, length, position) {
          const vfd = getVirtualFd(fd);
          if (!vfd) return undefined;
          return vfd.entry.write(buffer, offset, length, position)
            .then(({ bytesWritten }) => bytesWritten);
        },
        fstat(fd, options) {
          const vfd = getVirtualFd(fd);
          if (!vfd) return undefined;
          return vfd.entry.stat(options);
        },
        ftruncate(fd, len) {
          const vfd = getVirtualFd(fd);
          if (!vfd) return undefined;
          return vfd.entry.truncate(len).then(() => true);
        },
        fchmod(fd, mode) {
          const vfd = getVirtualFd(fd);
          if (!vfd) return undefined;
          return vfd.entry.chmod(mode).then(() => true);
        },
        fchown: noopFd,
        futimes(fd, atime, mtime) {
          const vfd = getVirtualFd(fd);
          if (!vfd) return undefined;
          return vfd.entry.utimes(atime, mtime).then(() => true);
        },
        fdatasync: noopFd,
        fsync: noopFd,

        createReadStream(path, options) {
          const pathStr = toPathStr(path);
          if (pathStr !== null) {
            const r = findVFSForPath(pathStr);
            if (r !== null) return r.vfs.createReadStream(r.path, options);
          }
          return undefined;
        },
        createWriteStream(path, options) {
          const pathStr = toPathStr(path);
          if (pathStr !== null) {
            const r = findVFSForPath(pathStr);
            if (r !== null) return r.vfs.createWriteStream(r.path, options);
          }
          return undefined;
        },

        watch(filename, options, listener) {
          if (typeof options === 'function') {
            listener = options;
            options = kEmptyObject;
          } else if (options != null) {
            validateObject(options, 'options');
          } else {
            options = kEmptyObject;
          }
          const pathStr = toPathStr(filename);
          if (pathStr !== null) {
            const r = findVFSForPath(pathStr);
            if (r !== null) {
              if (!r.vfs.existsSync(pathStr)) throw createENOENT('watch', pathStr);
              return r.vfs.watch(pathStr, options, listener);
            }
          }
          return undefined;
        },
        watchFile(filename, options, listener) {
          const pathStr = toPathStr(filename);
          if (pathStr === null) return undefined;
          const r = findVFSForPath(pathStr);
          if (r === null) return undefined;
          if (options === null || typeof options !== 'object') {
            listener = options;
            options = kEmptyObject;
          }
          return r.vfs.watchFile(pathStr, options, listener);
        },
        unwatchFile(filename, listener) {
          const pathStr = toPathStr(filename);
          if (pathStr === null) return undefined;
          const r = findVFSForPath(pathStr);
          if (r === null) return undefined;
          r.vfs.unwatchFile(pathStr, listener);
          return true;
        },
        promisesWatch(filename, options) {
          const pathStr = toPathStr(filename);
          if (pathStr === null) return undefined;
          const r = findVFSForPath(pathStr);
          if (r === null) return undefined;
          if (!r.vfs.existsSync(pathStr)) throw createENOENT('watch', pathStr);
          return r.vfs.promises.watch(pathStr, options);
        },

        readdir(path, options) {
          const promise = vfsOp(path, (vfs, n) => vfs.promises.readdir(n, options));
          if (promise !== undefined && options?.encoding === 'buffer' && !options?.withFileTypes) {
            return promise.then((result) => {
              for (let i = 0; i < result.length; i++) {
                if (typeof result[i] === 'string') result[i] = Buffer.from(result[i]);
              }
              return result;
            });
          }
          return promise;
        },
        lstat(path, options) {
          const pathStr = toPathStr(path);
          if (pathStr === null) return undefined;
          const r = findVFS(pathStr);
          if (r === null) return undefined;
          return r.vfs.promises.lstat(pathStr, options);
        },
        stat(path, options) {
          const promise = vfsOp(path, (vfs, n) => vfs.promises.stat(n, options));
          if (promise !== undefined && options?.throwIfNoEntry === false) {
            return promise.catch((err) => {
              if (err?.code === 'ENOENT') return undefined;
              throw err;
            });
          }
          return promise;
        },
        readFile(path, options) {
          if (typeof path === 'number') {
            const vfd = getVirtualFd(path);
            if (vfd) {
              const enc = typeof options === 'string' ? options : options?.encoding;
              if (enc && enc !== 'buffer') assertEncoding(enc);
              return vfd.entry.readFile(options);
            }
            return undefined;
          }
          const enc = typeof options === 'string' ? options : options?.encoding;
          if (enc && enc !== 'buffer') assertEncoding(enc);
          return vfsOp(path, (vfs, n) => vfs.promises.readFile(n, options));
        },
        realpath(path, options) {
          const promise = vfsOp(path, (vfs, n) => vfs.promises.realpath(n, options));
          if (promise !== undefined && options?.encoding === 'buffer') {
            return promise.then((result) => Buffer.from(result));
          }
          return promise;
        },
        access(path, mode) {
          return vfsOp(path, (vfs, n) => {
            if (mode != null && typeof mode !== 'number') {
              throw new ERR_INVALID_ARG_TYPE('mode', 'integer', mode);
            }
            return vfs.promises.access(n, mode).then(() => true);
          });
        },
        readlink(path, options) {
          const pathStr = toPathStr(path);
          if (pathStr === null) return undefined;
          const r = findVFS(pathStr);
          if (r === null) return undefined;
          const promise = r.vfs.promises.readlink(pathStr, options);
          if (options?.encoding === 'buffer') {
            return promise.then((result) => Buffer.from(result));
          }
          return promise;
        },
        chown: (path, uid, gid) =>
          vfsOp(path, (vfs, n) => vfs.promises.chown(n, uid, gid).then(() => true)),
        lchown: (path, uid, gid) =>
          vfsOp(path, (vfs, n) => vfs.promises.lchown(n, uid, gid).then(() => true)),
        lutimes: (path, atime, mtime) =>
          vfsOp(path, (vfs, n) => vfs.promises.lutimes(n, atime, mtime).then(() => true)),
        statfs(path, options) {
          const pathStr = toPathStr(path);
          if (pathStr !== null && findVFSWith(pathStr, 'statfs')) {
            if (options?.bigint) {
              return {
                __proto__: null,
                type: 0n, bsize: 4096n, blocks: 0n,
                bfree: 0n, bavail: 0n, files: 0n, ffree: 0n,
              };
            }
            return {
              __proto__: null,
              type: 0, bsize: 4096, blocks: 0,
              bfree: 0, bavail: 0, files: 0, ffree: 0,
            };
          }
          return undefined;
        },
        writeFile(path, data, options) {
          return vfsOp(path, (vfs, n) => vfs.promises.writeFile(n, data, options).then(() => true));
        },
        appendFile(path, data, options) {
          return vfsOp(path, (vfs, n) => vfs.promises.appendFile(n, data, options).then(() => true));
        },
        mkdir(path, options) {
          return vfsOp(path, (vfs, n) =>
            vfs.promises.mkdir(n, options).then((result) => ({ __proto__: null, result })));
        },
        rmdir: (path) => vfsOp(path, (vfs, n) => vfs.promises.rmdir(n).then(() => true)),
        rm(path, options) {
          return vfsOp(path, async (vfs, n) => {
            if (vfs === rootVFS) rmRootSync(n, options);
            else await vfs.promises.rm(n, options);
            return true;
          });
        },
        unlink: (path) => vfsOp(path, (vfs, n) => vfs.promises.unlink(n).then(() => true)),
        rename(oldPath, newPath) {
          return vfsOp(oldPath, (vfs, n) => {
            const destStr = toPathStr(newPath);
            checkSameVFS(n, destStr, 'rename', vfs);
            return vfs.promises.rename(n, destStr).then(() => true);
          });
        },
        copyFile(src, dest, mode) {
          return vfsOp(src, (vfs, n) => {
            const destStr = toPathStr(dest);
            checkSameVFS(n, destStr, 'copyfile', vfs);
            return vfs.promises.copyFile(n, destStr, mode).then(() => true);
          });
        },
        symlink(target, path, type) {
          return vfsOp(path, (vfs, n) => vfs.promises.symlink(target, n, type).then(() => true));
        },
        truncate: (path, len) =>
          vfsOp(path, (vfs, n) => vfs.promises.truncate(n, len).then(() => true)),
        link(existingPath, newPath) {
          return vfsOp(existingPath, (vfs, n) => {
            const destStr = toPathStr(newPath);
            checkSameVFS(n, destStr, 'link', vfs);
            return vfs.promises.link(n, destStr).then(() => true);
          });
        },
        mkdtemp(prefix, options) {
          const promise = vfsOp(prefix, (vfs, n) => vfs.promises.mkdtemp(n));
          if (promise !== undefined && options?.encoding === 'buffer') {
            return promise.then((result) => Buffer.from(result));
          }
          return promise;
        },
        chmod: (path, mode) =>
          vfsOp(path, (vfs, n) => vfs.promises.chmod(n, mode).then(() => true)),
        utimes: (path, atime, mtime) =>
          vfsOp(path, (vfs, n) => vfs.promises.utimes(n, atime, mtime).then(() => true)),
        open(path, flags, mode) {

          return vfsOp(path, async (vfs, n) => vfs.openSync(n, flags, mode));
        },
        promisesOpen(path, flags, mode) {
          const pathStr = toPathStr(path);
          if (pathStr !== null) {
            const r = findVFSForPath(pathStr);
            if (r !== null) {
              const fd = r.vfs.openSync(r.path, flags, mode);
              return PromiseResolve(createVfsFileHandle(getVirtualFd(fd)));
            }
          }
          return undefined;
        },
        lchmod: (path, mode) =>
          vfsOp(path, (vfs, n) => vfs.promises.lchmod(n, mode).then(() => true)),
      };
    }

    function installModuleLoaderOverrides() {
      const {
        legacyMainResolveExtensions,
        legacyMainResolveExtensionsIndexes,
        kLoaderOverrideNoResult,
        setLoaderOverrides,
      } = require('internal/modules/helpers');
      const { kResolvedByMainIndexNode } = legacyMainResolveExtensionsIndexes;
      const { internal: internalConstants } = internalBinding('constants');

      setLoaderOverrides({
        internalModuleStat(filename) {
          const r = findVFSOrRoot(filename);
          if (r === null) return undefined;
          return r.vfs === null ? UV_ENOENT : vfsStat(r.vfs, filename);
        },
        readFileSync(filename, options) {
          const pathStr = typeof filename === 'string' ? filename :
            (filename instanceof URL ? fileURLToPath(filename) : String(filename));
          const r = findVFSOrRoot(pathStr);
          if (r === null) return undefined;
          if (r.vfs === null) throw createENOENT('open', pathStr);
          return readVFS(r.vfs, pathStr, options);
        },
        realpathSync(filename) {
          const r = findVFSOrRoot(filename);
          if (r === null) return undefined;
          if (r.vfs === null || !r.vfs.existsSync(filename)) {
            throw createENOENT('realpath', filename);
          }
          return r.vfs.realpathSync(filename);
        },
        getResolutionRoot(pathStr) {
          const r = findVFSOrRoot(pathStr);
          if (r === null) return undefined;

          const boundary = r.vfs === null ?
            getNormalizedVfsRoot() : r.vfs.mountPoint;
          return StringPrototypeStartsWith(pathStr, boundary) ?
            boundary : undefined;
        },
        legacyMainResolve(pkgPath, main, base) {
          if (findVFSOrRoot(pkgPath) === null) return undefined;

          for (let i = 0; i < legacyMainResolveExtensions.length; i++) {
            const byMain = i <= kResolvedByMainIndexNode;
            if (byMain && !main) continue;
            const prefix = byMain ? main : '';
            const candidate = join(pkgPath, prefix + legacyMainResolveExtensions[i]);
            if (findVFSForStat(candidate)?.result === 0) return i;
          }

          const initial = main ? join(pkgPath, main) : join(pkgPath, 'index.js');
          throw new ERR_MODULE_NOT_FOUND(initial, base, undefined);
        },
        getFormatOfExtensionlessFile(filePath) {
          const r = findVFSOrRoot(filePath);
          if (r === null) return undefined;
          let content;
          try {
            content = r.vfs === null ? null : readVFS(r.vfs, filePath, null);
          } catch {
            return internalConstants.EXTENSIONLESS_FORMAT_JAVASCRIPT;
          }

          if (content && content.length >= 4 &&
              content[0] === 0x00 && content[1] === 0x61 &&
              content[2] === 0x73 && content[3] === 0x6d) {
            return internalConstants.EXTENSIONLESS_FORMAT_WASM;
          }
          return internalConstants.EXTENSIONLESS_FORMAT_JAVASCRIPT;
        },
        readPackageJSON(jsonPath, isESM, base, specifier) {
          const r = findVFSOrRoot(jsonPath);
          if (r === null) return undefined;
          if (r.vfs === null) return kLoaderOverrideNoResult;
          const { vfs } = r;
          if (vfsStat(vfs, jsonPath) !== 0) return kLoaderOverrideNoResult;
          let content;
          try {
            content = vfs.readFileSync(jsonPath);
          } catch {
            return kLoaderOverrideNoResult;
          }

          return nativeModulesBinding.parsePackageJSON(
            content, jsonPath, isESM, base, specifier);
        },
        getNearestParentPackageJSON(checkPath) {
          const r = findVFSOrRoot(checkPath);
          if (r === null) return undefined;
          if (r.vfs === null) return kLoaderOverrideNoResult;
          const found = findVFSPackageJSON(r.vfs, checkPath, r.normalized);
          return found.tuple ?? kLoaderOverrideNoResult;
        },
        getNearestParentPackageJSONType(checkPath) {
          const r = findVFSOrRoot(checkPath);
          if (r === null) return undefined;
          if (r.vfs === null) return kLoaderOverrideNoResult;
          const found = findVFSPackageJSON(r.vfs, checkPath, r.normalized);

          return found.tuple?.[2] ?? kLoaderOverrideNoResult;
        },
        getPackageScopeConfig(resolved) {
          let filePath;
          if (StringPrototypeStartsWith(resolved, 'file:')) {
            try {
              filePath = fileURLToPath(resolved);
            } catch {
              return undefined;
            }
          } else {
            filePath = resolved;
          }
          const r = findVFSOrRoot(filePath);
          if (r === null) return undefined;

          if (r.vfs === null) return join(dirname(filePath), 'package.json');
          const found = findVFSPackageJSON(r.vfs, filePath, r.normalized);
          if (found.tuple !== undefined) return found.tuple;
          return found.sentinel;
        },
        getPackageType(url) {
          let filePath;
          if (StringPrototypeStartsWith(url, 'file:')) {
            try {
              filePath = fileURLToPath(url);
            } catch {
              return undefined;
            }
          } else {
            filePath = url;
          }
          const r = findVFSOrRoot(filePath);
          if (r === null) return undefined;
          if (r.vfs === null) return kLoaderOverrideNoResult;
          const found = findVFSPackageJSON(r.vfs, filePath, r.normalized);
          if (found.tuple !== undefined) {

            const type = found.tuple[2];
            if (type === 'module' || type === 'commonjs') return type;
          }
          return kLoaderOverrideNoResult;
        },
      });
    }

    let originalDlopen;

    function installAddonLoader() {
      originalDlopen = process.dlopen;
      process.dlopen = function(module, filename, flags) {

        if (StringPrototypeStartsWith(filename, normalizedVfsRootPrefix)) {
          const { readFileSync } = require('fs');
          const { dlopenBinary } = internalBinding('process_methods');
          return dlopenBinary(module, filename, flags, readFileSync(filename));
        }

        if (flags === undefined) return originalDlopen(module, filename);
        return originalDlopen(module, filename, flags);
      };
    }

    function readVirtualBinary(pathStr) {
      const normalized = normalizeMountedPath(pathStr);
      if (!StringPrototypeStartsWith(normalized, normalizedVfsRootPrefix)) {
        return undefined;
      }
      const layerId = getLayerIdFromPath(normalized);
      const vfs = layerId === -1 ? undefined : activeVFSLayers.get(layerId);
      if (vfs === undefined || !vfs.shouldHandleNormalized(normalized)) {
        throw createENOENT('open', pathStr);
      }
      return vfs.readFileSync(normalized);
    }

    function installHooks() {
      if (hooksInstalled) return;
      debug('install hooks');
      normalizedVfsRoot = getNormalizedVfsRoot();
      normalizedVfsRootPrefix = normalizedVfsRoot + sep;
      rootVFS ??= new VirtualFileSystem(
        new ReservedRootProvider(activeVFSLayers),
        { __proto__: null, emitExperimentalWarning: false, [kReservedRoot]: true });
      installModuleLoaderOverrides();
      installAddonLoader();
      const { setVfsLibraryReader } = require('internal/ffi/vfs');
      setVfsLibraryReader(readVirtualBinary);
      vfsHandlerObj = createVfsHandlers();
      setVfsHandlers(vfsHandlerObj);
      hooksInstalled = true;
    }

    function uninstallHooks() {
      if (!hooksInstalled) return;
      debug('uninstall hooks');
      const { setLoaderOverrides } = require('internal/modules/helpers');
      setLoaderOverrides();
      setVfsHandlers(null);
      vfsHandlerObj = undefined;
      const { setVfsLibraryReader } = require('internal/ffi/vfs');
      setVfsLibraryReader(null);
      process.dlopen = originalDlopen;
      hooksInstalled = false;
    }

    module.exports = {
      registerVFS,
      deregisterVFS,
    };
  },

  "internal/vfs/sea": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectKeys,
    } = primordials;

    const {
      isSea,
      isVfsEnabled,
      isVfsArchiveEnabled,
      getAsset,
    } = internalBinding('sea');
    const { kEmptyObject } = require('internal/util');
    const {
      codes: {
        ERR_INVALID_STATE,
      },
    } = require('internal/errors');

    let initialized = false;

    function initSeaVfs(options = kEmptyObject) {
      if (initialized) {
        throw new ERR_INVALID_STATE('SEA VFS is already initialized');
      }
      initialized = true;

      if (!isSea() || !isVfsEnabled()) {
        return null;
      }

      const { VirtualFileSystem } = require('internal/vfs/file_system');

      let provider;
      if (isVfsArchiveEnabled()) {
        provider = createZipProvider(options.extraFiles);
      } else {
        const { SEAProvider } = require('internal/vfs/providers/sea');
        provider = new SEAProvider({ extraFiles: options.extraFiles });
      }

      const vfs = new VirtualFileSystem(provider, {
        emitExperimentalWarning: false,
      });
      vfs.mount();

      return vfs;
    }

    const kVfsArchiveAssetName = 'node:sea:vfs.zip';

    function createZipProvider(extraFiles) {
      const { Buffer } = require('buffer');
      const { ZipBuffer } = require('internal/zip');
      const { ZipProvider } = require('internal/vfs/providers/ziparchive');

      const archive = getAsset(kVfsArchiveAssetName);
      const zip = new ZipBuffer(Buffer.from(archive));

      if (extraFiles !== undefined) {
        const names = ObjectKeys(extraFiles);
        for (let i = 0; i < names.length; i++) {
          const content = extraFiles[names[i]];
          const data = typeof content === 'string' ? Buffer.from(content) : content;
          zip.addSync(names[i], data, { __proto__: null, method: 'store' });
        }
      }

      return new ZipProvider(zip);
    }

    module.exports = {
      initSeaVfs,
    };
  },

  "internal/ffi/vfs": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    let vfsLibraryReader = null;

    function setVfsLibraryReader(reader) {
      vfsLibraryReader = reader;
    }

    function getVfsLibraryReader() {
      return vfsLibraryReader;
    }

    module.exports = {
      getVfsLibraryReader,
      setVfsLibraryReader,
    };
  },

  "vfs": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeSymbolHasInstance,
    } = primordials;

    const { VirtualFileSystem } = require('internal/vfs/file_system');
    const { VirtualProvider } = require('internal/vfs/provider');
    const { MemoryProvider } = require('internal/vfs/providers/memory');
    const { RealFSProvider } = require('internal/vfs/providers/real');
    const { ZipProvider } = require('internal/vfs/providers/ziparchive');
    const { registerProvider } = require('internal/vfs/provider_registry');
    const { getVfsRoot } = require('internal/vfs/router');

    function create(provider, options) {

      if (provider != null &&
          !FunctionPrototypeSymbolHasInstance(VirtualProvider, provider) &&
          typeof provider === 'object') {
        options = provider;
        provider = undefined;
      }
      return new VirtualFileSystem(provider, options);
    }

    function vfsBase() {
      return getVfsRoot();
    }

    module.exports = {
      create,
      vfsBase,
      registerProvider,
      VirtualFileSystem,
      VirtualProvider,
      MemoryProvider,
      RealFSProvider,
      ZipProvider,
    };
  },

  // from node's internal/process/pre_execution
  "internal/vfs/load": function (module, exports, require, process, primordials) {
    const { ArrayPrototypeSplice } = primordials;
    const { ERR_VFS_INVALID_TARGET } = require('internal/errors').codes;
    const { getOptionValue } = require('internal/options');
    const { emitExperimentalWarning } = require('internal/util');

    let vfsMounted = false;
    let vfsLoadRoot;

    function finishVfsMounts() {
      if (vfsMounted) return;
      vfsMounted = true;

      const source = getOptionValue('--vfs-load');
      if (source === '') return;
      emitExperimentalWarning('--vfs-load');

      const fs = require('fs');
      const path = require('path');
      const { selectProvider } = require('internal/vfs/provider_registry');
      const { VirtualFileSystem, kLoadLayer } = require('internal/vfs/file_system');

      const resolvedSource = path.resolve(source);
      let stats;
      try {
        stats = fs.statSync(resolvedSource);
      } catch {
        throw new ERR_VFS_INVALID_TARGET(resolvedSource);
      }
      if (!stats.isDirectory() && !stats.isFile()) {
        throw new ERR_VFS_INVALID_TARGET(resolvedSource);
      }
      const provider = selectProvider(resolvedSource, stats);
      if (provider === null) {
        throw new ERR_VFS_INVALID_TARGET(resolvedSource);
      }
      const vfs = new VirtualFileSystem(provider, {
        __proto__: null,
        emitExperimentalWarning: false,
        [kLoadLayer]: true,
      });
      vfsLoadRoot = vfs.mount();
      ArrayPrototypeSplice(process.argv, 1, 0, resolvedSource);
    }

    module.exports = { finishVfsMounts, getVfsLoadRoot: () => vfsLoadRoot };
  },
}, {
  "internal/zip": () => require("spark:zip"),
});

module.exports = load("vfs");
