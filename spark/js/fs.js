"use strict";

// node's lib/fs.js and the files it's made of, over `binding` below, which
// answers what these ask of node's native side

const loop = require("spark:loop");
const internal = require("spark:internal");
const { Buffer } = require("node:buffer");
const { UVException } = internal.load("internal/errors");
const { errnoOf } = internal;
const { fs: constants } = internal.internalBinding("constants");

const {
  O_CREAT, O_EXCL, O_RDONLY, O_TRUNC, O_WRONLY, S_IFDIR, S_IFLNK, S_IFMT,
  S_IFREG, UV_DIRENT_DIR, UV_DIRENT_LINK,
} = constants;

const kUsePromises = Symbol("fs_use_promises_symbol");
const pieceLength = 512 * 1024;

// scripts can change directory, but the embedder can't, so it always gets a
// full path once they have
function located(path) {
  const text = typeof path === "string" ? path : Buffer.from(path).toString();
  // an empty one is never there, and isn't the current folder
  if (text === "" || text[0] === "/") return text;
  return `${folder()}/${text}`;
}

// where the folder is gone, what was asked for fails, and not the question where
// we are
function folder() {
  try {
    return internal.process().cwd();
  } catch (error) {
    if (error.syscall !== "uv_cwd") throw error;
    return internal.internalBinding("process_methods").directory();
  }
}

const unmasked = (mode) => mode & ~internal.process().umask?.();

function inEncoding(text, encoding) {
  if (encoding === undefined || encoding === null || encoding === "utf8" || encoding === "utf-8") {
    return text;
  }
  const bytes = Buffer.from(text);
  return encoding === "buffer" ? bytes : bytes.toString(encoding);
}

const viewOf = (buffer, offset = 0, length = buffer.byteLength - offset) =>
  new Uint8Array(buffer.buffer, buffer.byteOffset + offset, length);

// each operation is a generator that yields the natives it needs, as a name
// and arguments. `now` runs one through the natives that answer at once and
// `later` through those that answer with a promise. A native fails by throwing
// its error's code
function now(steps) {
  let step = steps.next();
  while (!step.done) {
    const [name, ...args] = step.value;
    let answer;
    try {
      answer = native[name](...args);
    } catch (code) {
      step = steps.throw(code);
      continue;
    }
    step = steps.next(answer);
  }
  return step.value;
}

function later(steps, done) {
  const go = (move, value) => {
    let step;
    try {
      step = steps[move](value);
    } catch (error) {
      done(error);
      return;
    }
    if (step.done) {
      done(null, step.value);
      return;
    }
    const [name, ...args] = step.value;
    native[`${name}Later`](...args).then(
      (answer) => go("next", answer),
      (code) => go("throw", code),
    );
  };
  go("next");
}

// a finished request's callback runs in a turn of the loop, not in a promise
// job, so that an error it throws is an uncaught one
const finished = [];
let waiting = 0;
// the FSEvents that keep the program going
const watching = new Set();

loop.addSource({
  step() {
    const next = finished.shift();
    if (next === undefined) return false;
    waiting--;
    // left as it is if this throws, for the listeners of uncaughtException
    const prior = native.setContext(next.frame);
    next.run();
    native.setContext(prior);
    return true;
  },
  wait: () => (finished.length > 0 ? 0 : -1),
  alive: () => finished.length > 0 || watching.size > 0,
  resources: () => [
    ...new Array(waiting).fill("FSReqCallback"),
    ...new Array(watching.size).fill("FSEventWrap"),
  ],
});

function finish(steps, callback) {
  const frame = native.getContext();
  waiting++;
  later(steps, (error, value) => {
    finished.push({ frame, run: () => callback(error, value) });
  });
}

class FSReqCallback {
  #cancelled = false;
  constructor(bigint) {
    this.bigint = bigint;
  }
  // only an operation that changes nothing is ever cancelled
  cancel() {
    this.#cancelled = true;
  }
  isCancelled() {
    return this.#cancelled;
  }
}

function failure(thrown, syscall, path, dest) {
  if (typeof thrown !== "string") return thrown;
  const context = { errno: errnoOf(thrown), code: thrown, syscall };
  if (path !== undefined) context.path = path || empty;
  if (dest !== undefined) context.dest = dest || empty;
  const error = new UVException(context);
  if (path === "") error.path = path;
  if (dest === "") error.dest = dest;
  return error;
}

// the message names an empty path too, as the ones node's native side writes do
const empty = { toString: () => "" };

// runs an operation the way the caller asked for: at once, with a request's
// callback or as a promise. A `context` gets the error instead of a throw
function perform(steps, request, syscall, path, dest, context) {
  if (request === undefined) {
    try {
      return now(steps);
    } catch (thrown) {
      if (context !== undefined && typeof thrown === "string") {
        context.errno = errnoOf(thrown);
        context.code = thrown;
        context.syscall = syscall;
        return undefined;
      }
      throw failure(thrown, syscall, path, dest);
    }
  }
  if (request === kUsePromises) {
    return new Promise((resolve, reject) => {
      later(steps, (error, value) => {
        if (error) reject(failure(error, syscall, path, dest));
        else resolve(value);
      });
    });
  }
  finish(steps, (error, value) => {
    if (request.isCancelled?.()) error = "ECANCELED";
    if (error) request.oncomplete(failure(error, syscall, path, dest));
    else if (value === undefined) request.oncomplete(null);
    else request.oncomplete(null, value);
  });
  return undefined;
}

function* one(...step) {
  return yield step;
}

function* quiet(...step) {
  yield step;
}

const atPath = (path, follow) => [located(path), follow];
const openFile = (fd) => {
  internal.load("internal/validators").validateInt32(fd, "fd", 0);
  return fd;
};
const atFile = (fd) => [openFile(fd), false];

const numbers = (values, bigint) =>
  bigint ? BigInt64Array.from(values, BigInt) : Float64Array.from(values);

function* statistics(step, bigint, optionalEntry) {
  try {
    return numbers(yield step, bigint);
  } catch (code) {
    // node forgives ENOTDIR for stat but not for lstat
    const absent = code === "ENOENT" || (code === "ENOTDIR" && step[0] === "stat");
    if (optionalEntry && absent) return undefined;
    throw code;
  }
}

function* listing(path, encoding, withTypes) {
  const flat = yield ["readdir", located(path)];
  const entries = [];
  for (let i = 0; i < flat.length; i += 2) entries.push([flat[i], flat[i + 1]]);
  entries.sort((a, b) => (a[0] < b[0] ? -1 : 1));
  const names = entries.map((entry) => inEncoding(entry[0], encoding));
  return withTypes ? [names, entries.map((entry) => entry[1])] : names;
}

const isDirectoryMode = (stats) => (stats[1] & S_IFMT) === S_IFDIR;

function* isDirectoryAt(path) {
  try {
    return isDirectoryMode(yield ["stat", path]);
  } catch {
    return false;
  }
}

function* listingBelow(root, encoding, withTypes) {
  const names = [];
  const types = [];
  const counts = [];
  const dirs = [""];
  for (let d = 0; d < dirs.length; d++) {
    const dir = dirs[d];
    const full = dir === "" ? located(root) : `${located(root)}/${dir}`;
    const found = yield* listing(full, "utf8", true);
    counts.push(found[0].length);
    for (let i = 0; i < found[0].length; i++) {
      const relative = dir === "" ? found[0][i] : `${dir}/${found[0][i]}`;
      names.push(inEncoding(withTypes ? found[0][i] : relative, encoding));
      types.push(found[1][i]);
      if (
        found[1][i] === UV_DIRENT_DIR ||
        (found[1][i] === UV_DIRENT_LINK && (yield* isDirectoryAt(`${full}/${found[0][i]}`)))
      ) {
        dirs.push(relative);
      }
    }
  }
  if (!withTypes) return names;
  return [names, types, counts, dirs.map((dir) => inEncoding(dir, encoding))];
}

const parentOf = (path) => {
  const cut = path.replace(/\/+$/, "").lastIndexOf("/");
  return cut <= 0 ? "/" : path.slice(0, cut);
};

// makes the directories that are missing on the way to `path`, whose parts can
// be "..". Returns the first one it made
function* directories(path, mode) {
  if (located(path) === "") throw "ENOENT";
  const paths = [path];
  const tried = new Set();
  let first;
  while (paths.length > 0) {
    const next = paths.pop();
    try {
      yield ["mkdir", located(next), unmasked(mode)];
      first ??= next;
    } catch (code) {
      const end = next.lastIndexOf("/");
      if (code === "ENOENT" && end >= 0 && !tried.has(next)) {
        tried.add(next);
        paths.push(next, next.slice(0, end));
      } else if (["ENOENT", "EACCES", "ENOSPC", "ENOTDIR", "EPERM"].includes(code)) {
        throw code;
      } else if (!isDirectoryMode(yield ["stat", located(next)])) {
        throw code === "EEXIST" && paths.length > 0 ? "ENOTDIR" : "EEXIST";
      }
    }
  }
  return first;
}

const letters = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789";

function* temporary(prefix, encoding) {
  const text = typeof prefix === "string" ? prefix : Buffer.from(prefix).toString();
  for (let tries = 0; ; tries++) {
    let name = text;
    for (let i = 0; i < 6; i++) {
      name += letters[Math.floor(Math.random() * letters.length)];
    }
    try {
      yield ["mkdir", located(name), 0o700];
      return inEncoding(name, encoding);
    } catch (code) {
      if (code !== "EEXIST" || tries > 100) throw code;
    }
  }
}

function* copy(source, destination, flags) {
  const from = yield ["open", located(source), O_RDONLY, 0];
  try {
    const stats = yield ["fstat", from];
    if (isDirectoryMode(stats)) throw "EISDIR";
    const to = yield [
      "open",
      located(destination),
      O_WRONLY | O_CREAT | (flags & constants.COPYFILE_EXCL ? O_EXCL : 0),
      unmasked(stats[1] & 0o777),
    ];
    try {
      const other = yield ["fstat", to];
      if (other[0] === stats[0] && other[7] === stats[7]) return;
      yield ["truncate", to, 0];
      for (;;) {
        const piece = yield ["read", from, pieceLength];
        if (piece.byteLength === 0) break;
        yield ["write", to, new Uint8Array(piece)];
      }
      yield ["setMode", ...atFile(to), stats[1] & 0o7777];
    } finally {
      yield ["close", to];
    }
  } finally {
    yield ["close", from];
  }
}

function* removal(path, recursive) {
  const full = located(path);
  let stats;
  try {
    stats = yield ["lstat", full];
  } catch (code) {
    if (code === "ENOENT") return;
    throw code;
  }
  if (!isDirectoryMode(stats)) {
    yield ["unlink", full];
    return;
  }
  if (!recursive) throw "EISDIR";
  for (const name of yield* listing(full)) yield* removal(`${full}/${name}`, true);
  yield ["rmdir", full];
}

function* reading(fd, buffer, offset, length, position) {
  const piece = yield ["read", fd, length, position];
  if (piece.byteLength > 0) {
    viewOf(buffer, offset, piece.byteLength).set(new Uint8Array(piece));
  }
  return piece.byteLength;
}

function* writing(fd, bytes, position) {
  return yield [
    "write",
    fd,
    bytes,
    typeof position === "number" && position >= 0 ? position : undefined,
  ];
}

function* everything(fd) {
  const pieces = [];
  for (;;) {
    const piece = yield ["read", fd, pieceLength];
    if (piece.byteLength === 0) return Buffer.concat(pieces);
    pieces.push(Buffer.from(piece));
  }
}

function* writingAll(fd, bytes) {
  let at = 0;
  while (at < bytes.byteLength) at += yield ["write", fd, viewOf(bytes, at)];
}

const openings = (path, flags, mode) =>
  one("open", located(path), flags, unmasked(mode));

const { codes } = internal.load("internal/errors");

// node's native side throws plain errors with a code
const coded = (code, message, Base = Error) => Object.assign(new Base(message), { code });

// what `cp` refuses to do, before it copies anything
function checkCopy(source, destination, dereference, recursive) {
  const lookup = dereference ? "stat" : "lstat";
  const look = (path, mayMiss) => {
    try {
      return now(statistics([lookup, located(path)], false, mayMiss));
    } catch (thrown) {
      throw failure(thrown, lookup, path);
    }
  };
  const from = look(source, false);
  let to;
  try {
    to = look(destination, true);
  } catch (error) {
    // making it says what's wrong, if there is a path
    if (destination === "") throw error;
  }
  const isDirectory = isDirectoryMode(from);
  const isSame = (stats) => from[0] === stats[0] && from[7] === stats[7];
  if (to !== undefined) {
    if (isSame(to)) {
      throw coded("ERR_FS_CP_EINVAL", `src and dest cannot be the same ${destination}`);
    }
    if (isDirectory && !isDirectoryMode(to)) {
      throw coded(
        "ERR_FS_CP_DIR_TO_NON_DIR",
        `Cannot overwrite non-directory ${destination} with directory ${source}`,
      );
    }
    if (!isDirectory && isDirectoryMode(to)) {
      throw coded(
        "ERR_FS_CP_NON_DIR_TO_DIR",
        `Cannot overwrite directory ${destination} with non-directory ${source}`,
      );
    }
  }
  const inside = source.endsWith("/") ? source : `${source}/`;
  const intoSelf = () =>
    coded("ERR_FS_CP_EINVAL", `Cannot copy ${inside} to a subdirectory of self ${destination}`);
  if (isDirectory && destination.startsWith(inside)) throw intoSelf();
  const { dirname } = require("node:path");
  const above = dirname(destination);
  for (let at = above; at !== dirname(source) && dirname(at) !== at; at = dirname(at)) {
    let stats;
    try {
      stats = native.stat(located(at));
    } catch {
      break;
    }
    if (isSame(stats)) throw intoSelf();
  }
  if (isDirectory && !recursive) {
    throw coded(
      "ERR_FS_EISDIR",
      `Recursive option not enabled, cannot copy a directory: ${inside}`,
    );
  }
  const kind = from[1] & S_IFMT;
  if (kind === constants.S_IFSOCK) {
    throw coded("ERR_FS_CP_SOCKET", `Cannot copy a socket file: ${destination}`);
  }
  if (kind === constants.S_IFIFO) {
    throw coded("ERR_FS_CP_FIFO_PIPE", `Cannot copy a FIFO pipe: ${destination}`);
  }
  try {
    now(directories(above, 0o777));
  } catch {
    // the copy itself says so
  }
}

function* statsAt(path, lookup = "stat") {
  try {
    return yield [lookup, located(path)];
  } catch (code) {
    if (code === "ENOENT" || code === "ENOTDIR") return undefined;
    throw code;
  }
}

// what went wrong while copying a tree, and where
class CopyFailure {
  constructor(thrown, syscall, path) {
    this.thrown = thrown;
    this.syscall = syscall;
    this.path = path;
  }
  toError() {
    return failure(this.thrown, this.syscall, this.path);
  }
}

// one step of copying a tree, which fails with where it did
function* at(path, steps, syscall = "cp") {
  try {
    return yield* steps;
  } catch (thrown) {
    throw thrown instanceof CopyFailure ? thrown : new CopyFailure(thrown, syscall, path);
  }
}

function* copyLink(from, to, how) {
  const { dirname, isAbsolute, resolve } = require("node:path");
  const { isSrcSubdir } = load("internal/fs/cp/cp");
  const text = yield* at(dirname(to), one("readlink", located(from)));
  let target = text;
  if (!how.verbatim) {
    const present = (yield* statsAt(to)) && (yield* statsAt(to, "lstat"));
    if (present && (present[1] & S_IFMT) === S_IFLNK) {
      const old = yield* at(dirname(to), one("readlink", located(to)));
      if ((yield* isDirectoryAt(located(text))) && isSrcSubdir(text, old)) {
        throw coded("ERR_FS_CP_EINVAL", `Cannot copy ${text} to a subdirectory of self ${old}`);
      }
      if ((yield* isDirectoryAt(located(to))) && isSrcSubdir(old, text)) {
        throw coded("ERR_FS_CP_SYMLINK_TO_SUBDIRECTORY", `cannot overwrite ${old} with ${text}`);
      }
      yield* at(dirname(to), quiet("unlink", located(to)));
    } else if (present && (present[1] & S_IFMT) === S_IFREG) {
      throw new CopyFailure("EEXIST", "cp", to);
    }
    if (!isAbsolute(text)) target = resolve(dirname(from), text);
  }
  yield* at(dirname(to), quiet("symlink", target, located(to)));
}

function* copyTimes(from, to) {
  const stats = yield* at(from, one("stat", located(from)), "stat");
  const time = (i) => stats[i] + stats[i + 1] / 1e9;
  yield* at(to, quiet("setTimes", ...atPath(to, true), time(10), time(12)), "utime");
}

const occupied = (path) =>
  coded(
    "ERR_FS_CP_EEXIST",
    `[ERR_FS_CP_EEXIST]: Target already exists: cp returned EEXIST (${path} already exists)`,
  );

function* copyEntry(from, to, how) {
  const { dirname } = require("node:path");
  let stats = yield* at(from, one("lstat", located(from)), "lstat");
  const isLink = (stats[1] & S_IFMT) === S_IFLNK;
  if (isLink) {
    if (!how.dereference) {
      yield* copyLink(from, to, how);
      return;
    }
    stats = yield* at(from, one("stat", located(from)), "stat");
  }
  const kind = stats[1] & S_IFMT;
  const permissions = stats[1] & 0o7777;
  if (kind === S_IFDIR) {
    const made = how.fresh || !isLink || !(yield* at(to, statsAt(to)));
    yield* copyDirectory(from, to, how, made, permissions);
  } else if (kind === S_IFREG) {
    if (!how.fresh) {
      const present = yield* at(to, statsAt(to));
      if (present !== undefined) {
        if (!how.force) {
          if (how.errorOnExist) throw occupied(to);
          return;
        }
        if (isLink) {
          yield* at(to, quiet(isDirectoryMode(present) ? "rmdir" : "unlink", located(to)));
        }
      }
    }
    const flags = how.fresh ? how.flags | constants.COPYFILE_EXCL : 0;
    yield* how.fresh
      ? at(to, copy(from, to, flags), "copyfile")
      : at(dirname(to), copy(from, to, flags));
    if (how.timestamps) yield* copyTimes(from, to);
    yield* at(to, quiet("setMode", ...atPath(to, true), permissions));
  } else if (how.fresh) {
    throw { special: kind, path: to };
  }
}

function* copyDirectory(from, to, how, make, permissions) {
  let made = make;
  if (make) {
    try {
      yield ["mkdir", located(to), unmasked(0o777)];
    } catch (code) {
      if (how.fresh) throw new CopyFailure(code, "mkdir", to);
      if (code !== "EEXIST" || !(yield* isDirectoryAt(located(to)))) {
        throw new CopyFailure(code, "cp", to);
      }
      made = false;
    }
  }
  const { join } = require("node:path");
  for (const name of yield* at(from, listing(from))) {
    yield* copyEntry(join(from, name), join(to, name), how);
  }
  // the source can be read-only, so this waits until all is in it
  if (made) yield* at(to, quiet("setMode", ...atPath(to, true), permissions));
  if (how.timestamps) yield* copyTimes(from, to);
}

function* copyTree(from, to, how) {
  if (!how.fresh) yield* at(to, directories(parentOf(to), 0o777));
  const stats = yield* at(from, one("stat", located(from)), "stat");
  yield* copyDirectory(from, to, how, true, stats[1] & 0o7777);
}

const copyOptions = (force, dereference, errorOnExist, verbatim, timestamps) => ({
  force, dereference, errorOnExist, verbatim, timestamps, fresh: false, flags: 0,
});

function copyTreeNow(source, destination, ...options) {
  try {
    now(copyTree(source, destination, copyOptions(...options)));
  } catch (thrown) {
    throw thrown instanceof CopyFailure ? thrown.toError() : thrown;
  }
}

// a job runs an operation and hands its `ondone` the answers
class Job {
  run() {
    finish(this.steps(), (error, answers) => {
      if (error) this.ondone(failure(error, this.syscall, this.path));
      else this.ondone(null, ...(answers ?? []));
    });
    return undefined;
  }
}

class ReadFileJob extends Job {
  syscall = "open";
  constructor(path, flags, limit) {
    super();
    this.path = path;
    this.flags = flags;
    this.limit = limit;
  }
  // a file larger than `limit` comes back open, with its size
  *steps() {
    const fd = yield ["open", located(this.path), this.flags, unmasked(0o666)];
    this.syscall = "read";
    let left = false;
    try {
      const stats = yield ["fstat", fd];
      const size = (stats[1] & S_IFMT) === S_IFREG ? stats[8] : 0;
      if (size > this.limit) {
        left = true;
        return [undefined, fd, size, undefined];
      }
      return [yield* everything(fd), -1, size, undefined];
    } finally {
      if (!left) yield ["close", fd];
    }
  }
}

class WriteFileJob extends Job {
  syscall = "open";
  constructor(path, flags, mode, data) {
    super();
    this.path = path;
    this.flags = flags;
    this.mode = mode;
    // what it holds now, whatever becomes of its buffer
    this.data = Buffer.from(native.bytesNow(data));
  }
  *steps() {
    const fd = yield ["open", located(this.path), this.flags, unmasked(this.mode)];
    this.syscall = "write";
    try {
      yield* writingAll(fd, this.data);
    } finally {
      yield ["close", fd];
    }
  }
}

// copies into a directory that isn't there yet
class CpDirJob {
  constructor(source, destination, ...options) {
    const flags = options.pop();
    const how = { ...copyOptions(...options), fresh: true, flags };
    this.steps = () => copyTree(source, destination, how);
  }
  run() {
    finish(this.steps(), (thrown) => {
      if (thrown?.special === undefined) {
        this.ondone(thrown instanceof CopyFailure ? thrown.toError() : thrown);
        return;
      }
      const kinds = { [constants.S_IFSOCK]: "socket", [constants.S_IFIFO]: "fifo" };
      this.ondone(null, kinds[thrown.special] ?? "unknown", thrown.path);
    });
  }
}

class OpenFile {
  constructor(fd) {
    this.fd = fd;
  }
  getAsyncId() {
    return 0;
  }
  close() {
    const { fd } = this;
    this.fd = -1;
    return perform(quiet("close", fd), kUsePromises, "close");
  }
  closeSync() {
    const { fd } = this;
    this.fd = -1;
    perform(quiet("close", fd), undefined, "close");
  }
  releaseFD() {
    const { fd } = this;
    this.fd = -1;
    return fd;
  }
}

function* handle(path, flags, mode) {
  return new OpenFile(yield* openings(path, flags, mode));
}

// watches a path by asking for its stats over and over
class StatWatcher {
  constructor(bigint) {
    this.bigint = bigint;
    this.timer = undefined;
    this.refed = true;
  }
  start(path, interval) {
    const { setInterval } = require("node:timers");
    const look = () => {
      try {
        return native.stat(located(path));
      } catch (code) {
        return { code };
      }
    };
    const values = (stats) => (Array.isArray(stats) ? stats : new Array(18).fill(0));
    let old = look();
    const tell = (next) => {
      this.onchange(
        Array.isArray(next) ? 0 : errnoOf(next.code),
        numbers([...values(next), ...values(old)], this.bigint),
      );
    };
    if (!Array.isArray(old)) {
      finish((function* () {})(), () => {
        if (this.timer !== undefined) tell(old);
      });
    }
    this.timer = setInterval(() => {
      const next = look();
      if (values(next).some((value, i) => i !== 10 && i !== 11 && value !== values(old)[i])) {
        tell(next);
      }
      old = next;
    }, Math.max(interval, 1));
    if (!this.refed) this.timer.unref();
    return 0;
  }
  ref() {
    this.refed = true;
    this.timer?.ref();
  }
  unref() {
    this.refed = false;
    this.timer?.unref();
  }
  close() {
    if (this.timer !== undefined) require("node:timers").clearInterval(this.timer);
    this.timer = undefined;
  }
  getAsyncId() {
    return 0;
  }
}

class FSEvent {
  #fd;
  #refed = true;
  get initialized() {
    return this.#fd !== undefined;
  }
  start(path, persistent, _recursive, encoding) {
    try {
      this.#fd = native.watch(located(path));
    } catch (code) {
      if (typeof code !== "string") throw code;
      return errnoOf(code);
    }
    this.#refed &&= persistent;
    this.#settle();
    this.#listen(this.#fd, encoding, native.getContext());
    return 0;
  }
  #listen(fd, encoding, frame) {
    native.nextChangesLater(fd).then((changes) => {
      if (this.#fd !== fd) return;
      for (let i = 0; i < changes.length; i += 2) {
        waiting++;
        const run = () => {
          if (this.#fd !== fd) return;
          this.onchange(0, changes[i], inEncoding(changes[i + 1], encoding));
        };
        finished.push({ frame, run });
      }
      this.#listen(fd, encoding, frame);
    }, () => {});
  }
  #settle() {
    if (this.hasRef() && this.initialized) watching.add(this);
    else watching.delete(this);
  }
  ref() {
    this.#refed = true;
    this.#settle();
  }
  unref() {
    this.#refed = false;
    this.#settle();
  }
  hasRef() {
    return this.#refed;
  }
  close() {
    if (!this.initialized) return;
    native.unwatch(this.#fd);
    this.#fd = undefined;
    this.#settle();
  }
  getAsyncId() {
    return 0;
  }
}

function modeError(Base, code, message) {
  return Object.assign(new Base(message), { code });
}

function validMode(mode) {
  if (mode === undefined || mode === null) return 0;
  if (typeof mode !== "number") {
    throw coded("ERR_INVALID_ARG_TYPE", "mode must be int32 or null/undefined", TypeError);
  }
  if (!Number.isFinite(mode)) {
    throw coded("ERR_OUT_OF_RANGE", "mode is out of range", RangeError);
  }
  if (Math.trunc(mode) < 0 || Math.trunc(mode) > 7) {
    throw coded("ERR_OUT_OF_RANGE", "mode is out of range: >= 0 && <= 7", RangeError);
  }
  return Math.trunc(mode);
}

const simple = (name) => (path, request) =>
  perform(quiet(name, located(path)), request, name, path);

const binding = {
  FSReqCallback,
  ReadFileJob,
  WriteFileJob,
  CpDirJob,
  FileHandle: OpenFile,
  StatWatcher,
  kUsePromises,
  kFsStatsFieldsNumber: 18,
  statValues: new Float64Array(36),
  bigintStatValues: new BigInt64Array(36),
  access: (path, mode, request) =>
    perform(quiet("access", located(path), validMode(mode)), request, "access", path),
  existsSync(path) {
    try {
      native.access(located(path), 0);
      return true;
    } catch {
      return false;
    }
  },
  open: (path, flags, mode, request) =>
    perform(openings(path, flags, mode), request, "open", path),
  openFileHandle: (path, flags, mode, request) =>
    perform(handle(path, flags, mode), request, "open", path),
  handleToFd: () => -1,
  close: (fd, request) => perform(quiet("close", openFile(fd)), request, "close"),
  read: (fd, buffer, offset, length, position, request) =>
    perform(reading(openFile(fd), buffer, offset, length, position), request, "read"),
  readBuffers: (fd, buffers, position, request) =>
    perform(
      (function* () {
        let total = 0;
        for (const buffer of buffers) {
          const from = typeof position === "number" ? position + total : -1;
          const got = yield* reading(fd, buffer, 0, buffer.byteLength, from);
          total += got;
          if (got < buffer.byteLength) break;
        }
        return total;
      })(),
      request,
      "read",
    ),
  writeBuffer: (fd, buffer, offset, length, position, request, context) =>
    perform(
      writing(fd, viewOf(buffer, offset, length), position),
      request,
      "write",
      undefined,
      undefined,
      context,
    ),
  writeString: (fd, text, position, encoding, request, context) =>
    perform(
      writing(fd, Buffer.from(text, encoding ?? "utf8"), position),
      request,
      "write",
      undefined,
      undefined,
      context,
    ),
  writeBuffers: (fd, buffers, position, request) =>
    perform(
      writing(fd, Buffer.concat(buffers.map((buffer) => viewOf(buffer))), position),
      request,
      "write",
    ),
  readFileUtf8(path, flags) {
    if (typeof path === "number") {
      return perform(everything(path), undefined, "read").utf8Slice();
    }
    if (flags === O_RDONLY) {
      try {
        return Buffer.from(native.readFile(located(path))).utf8Slice();
      } catch (code) {
        throw code === "EISDIR" ? failure(code, "read") : failure(code, "open", path);
      }
    }
    const fd = binding.open(path, flags, 0o666);
    try {
      return perform(everything(fd), undefined, "read").utf8Slice();
    } finally {
      native.close(fd);
    }
  },
  writeFileUtf8(path, text, flags, mode) {
    const fd = typeof path === "number" ? path : binding.open(path, flags, mode);
    try {
      perform(writingAll(fd, Buffer.from(text)), undefined, "write", fd === path ? undefined : path);
    } finally {
      if (fd !== path) native.close(fd);
    }
  },
  stat: (path, bigint, request, throws) =>
    perform(statistics(["stat", located(path)], bigint, throws === false), request, "stat", path),
  lstat: (path, bigint, request, throws) =>
    perform(statistics(["lstat", located(path)], bigint, throws === false), request, "lstat", path),
  fstat: (fd, bigint, request) =>
    perform(statistics(["fstat", openFile(fd)], bigint, false), request, "fstat"),
  statfs: (path, bigint, request) =>
    perform(
      (function* () {
        const [type, bsize, blocks, bfree, bavail, files, ffree] = yield [
          "statfs",
          located(path),
        ];
        return numbers([type, bsize, blocks, bfree, bavail, files, ffree, bsize], bigint);
      })(),
      request,
      "statfs",
      path,
    ),
  readdir: (path, encoding, withTypes, request) =>
    perform(listing(path, encoding, withTypes), request, "scandir", path),
  readdirRecursive: (path, encoding, withTypes, request) =>
    perform(listingBelow(path, encoding, withTypes), request, "scandir", path),
  readlink: (path, encoding, request) =>
    perform(
      (function* () {
        return inEncoding(yield ["readlink", located(path)], encoding);
      })(),
      request,
      "readlink",
      path,
    ),
  realpath: (path, encoding, request) =>
    perform(
      (function* () {
        return inEncoding(yield ["realpath", located(path)], encoding);
      })(),
      request,
      "realpath",
      path,
    ),
  mkdir: (path, mode, recursive, request) =>
    perform(
      recursive ? directories(path, mode) : quiet("mkdir", located(path), unmasked(mode)),
      request,
      "mkdir",
      path,
    ),
  mkdtemp: (prefix, encoding, request) =>
    perform(temporary(prefix, encoding), request, "mkdtemp", `${prefix}XXXXXX`),
  rmdir: simple("rmdir"),
  unlink: simple("unlink"),
  rmSync(path, retries, recursive) {
    try {
      now(removal(path, recursive));
    } catch (code) {
      if (code === "EISDIR") {
        throw new codes.ERR_FS_EISDIR({
          code: "EISDIR",
          message: "is a directory",
          path,
          syscall: "rm",
          errno: -errnoOf("EISDIR"),
        });
      }
      throw failure(code, "rm", path);
    }
  },
  rename: (from, to, request) =>
    perform(quiet("rename", located(from), located(to)), request, "rename", from, to),
  link: (from, to, request) =>
    perform(quiet("link", located(from), located(to)), request, "link", from, to),
  symlink: (target, path, flags, request) =>
    perform(quiet("symlink", `${target}`, located(path)), request, "symlink", target, path),
  copyFile: (from, to, flags, request) =>
    perform(copy(from, to, validMode(flags)), request, "copyfile", from, to),
  chmod: (path, mode, request) =>
    perform(quiet("setMode", ...atPath(path, true), mode), request, "chmod", path),
  fchmod: (fd, mode, request) =>
    perform(quiet("setMode", ...atFile(fd), mode), request, "fchmod"),
  chown: (path, uid, gid, request) =>
    perform(quiet("setOwner", ...atPath(path, true), uid, gid), request, "chown", path),
  fchown: (fd, uid, gid, request) =>
    perform(quiet("setOwner", ...atFile(fd), uid, gid), request, "fchown"),
  lchown: (path, uid, gid, request) =>
    perform(quiet("setOwner", ...atPath(path, false), uid, gid), request, "lchown", path),
  utimes: (path, atime, mtime, request) =>
    perform(quiet("setTimes", ...atPath(path, true), atime, mtime), request, "utime", path),
  futimes: (fd, atime, mtime, request) =>
    perform(quiet("setTimes", ...atFile(fd), atime, mtime), request, "futime"),
  lutimes: (path, atime, mtime, request) =>
    perform(quiet("setTimes", ...atPath(path, false), atime, mtime), request, "lutime", path),
  ftruncate: (fd, length, request) =>
    perform(quiet("truncate", openFile(fd), length ?? 0), request, "ftruncate"),
  fsync: (fd, request) => perform(quiet("sync", openFile(fd)), request, "fsync"),
  fdatasync: (fd, request) => perform(quiet("sync", openFile(fd)), request, "fdatasync"),
  cpSyncCheckPaths: checkCopy,
  cpSyncCopyDir: copyTreeNow,
  cpSyncOverrideFile(source, destination, mode, timestamps) {
    const fs = module.exports;
    fs.unlinkSync(destination);
    fs.copyFileSync(source, destination, mode);
    if (timestamps) {
      const times = fs.statSync(source);
      fs.utimesSync(destination, times.atime, times.mtime);
    }
  },
  // 0 for a file, 1 for a directory, and below that for nothing
  internalModuleStat(path) {
    try {
      return isDirectoryMode(native.stat(located(path))) ? 1 : 0;
    } catch {
      return -2;
    }
  },
  legacyMainResolve(directory, main, base) {
    const { resolve } = require("node:path");
    const tries = main
      ? ["", ".js", ".json", ".node", "/index.js", "/index.json", "/index.node"].map(
          (end) => `${main}${end}`,
        )
      : new Array(7).fill(undefined);
    const all = [...tries, "index.js", "index.json", "index.node"];
    for (let i = 0; i < all.length; i++) {
      if (all[i] === undefined) continue;
      if (binding.internalModuleStat(resolve(directory, all[i])) === 0) return i;
    }
    if (typeof base !== "string") {
      throw new codes.ERR_INVALID_ARG_TYPE("base", ["string", "URL"], base);
    }
    const { fileURLToPath } = require("node:url");
    const looked = resolve(directory, tries[0] ?? "index.js");
    throw new codes.ERR_MODULE_NOT_FOUND(looked, fileURLToPath(base), undefined);
  },
  // 0 for javascript and 1 for wasm
  getFormatOfExtensionlessFile(path) {
    const fd = binding.open(path, O_RDONLY, 0);
    try {
      const head = new Uint8Array(native.read(fd, 4));
      return head.length === 4 && head[0] === 0 && head[1] === 0x61 &&
        head[2] === 0x73 && head[3] === 0x6d ? 1 : 0;
    } finally {
      native.close(fd);
    }
  },
};
internal.addBinding("fs", () => binding);

class DirectoryHandle {
  constructor(path) {
    this.path = path;
    this.entries = undefined;
  }
  *take(encoding, count) {
    if (this.entries === undefined) {
      const [names, types] = yield* listing(this.path, encoding, true);
      this.entries = names.flatMap((name, i) => [name, types[i]]);
    }
    const some = this.entries.splice(0, count * 2);
    return some.length === 0 ? null : some;
  }
  read(encoding, count, request) {
    return perform(this.take(encoding, count), request, "scandir", this.path);
  }
  close(request) {
    return perform((function* () {})(), request, "closedir");
  }
}

function* openDirectory(path) {
  // libuv opens the directory here, so a bad path fails now
  yield ["readdir", located(path)];
  return new DirectoryHandle(path);
}

internal.addBinding("fs_dir", () => ({
  opendir: (path, encoding, request) =>
    perform(openDirectory(path), request, "opendir", path),
  opendirSync: (path) => perform(openDirectory(path), undefined, "opendir", path),
}));

internal.addBinding("fs_event_wrap", () => ({ FSEvent }));

const load = internal.port(require, {
  "fs": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayFromAsync,
      ArrayPrototypePush,
      BigIntPrototypeToString,
      FunctionPrototypeCall,
      MathMax,
      Number,
      ObjectDefineProperties,
      ObjectDefineProperty,
      Promise,
      PromisePrototypeThen,
      PromiseResolve,
      ReflectApply,
      SafeMap,
      SafeSet,
      StringPrototypeCharCodeAt,
      StringPrototypeIndexOf,
      StringPrototypeSlice,
      SymbolDispose,
      uncurryThis,
    } = primordials;

    const { fs: constants } = internalBinding('constants');
    const {
      S_IFIFO,
      S_IFLNK,
      S_IFMT,
      S_IFREG,
      S_IFSOCK,
      F_OK,
      O_WRONLY,
      O_SYMLINK,
    } = constants;

    const pathModule = require('path');
    const { isArrayBufferView } = require('internal/util/types');

    const binding = internalBinding('fs');

    const { Buffer } = require('buffer');
    const { isBuffer: BufferIsBuffer } = Buffer;
    const BufferToString = uncurryThis(Buffer.prototype.toString);
    const {
      AbortError,
      aggregateTwoErrors,
      codes: {
        ERR_ACCESS_DENIED,
        ERR_FS_FILE_TOO_LARGE,
        ERR_INVALID_ARG_VALUE,
      },
    } = require('internal/errors');

    const {
      FSReqCallback,
      ReadFileJob,
      WriteFileJob,
    } = binding;
    const { toPathIfFileURL } = require('internal/url');
    const {
      customPromisifyArgs: kCustomPromisifyArgsSymbol,
      getLazy,
      kEmptyObject,
      promisify: {
        custom: kCustomPromisifiedSymbol,
      },
      SideEffectFreeRegExpPrototypeExec,
      defineLazyProperties,
      isWindows,
      isMacOS,
    } = require('internal/util');
    const {
      constants: {
        kIoMaxLength,
        kReadFileBufferLength,
        kMaxUserId,
      },
      collectRecursiveReaddirResult,
      copyObject,
      Dirent,
      getDirents,
      getRecursiveDirents,
      getOptions,
      getValidatedFd,
      getValidatedPath,
      handleErrorFromBinding,
      preprocessSymlinkDestination,
      Stats,
      getReadFileBuffer,
      getReadFileBufferByteLengthName,
      getStatFsFromBinding,
      getStatsFromBinding,
      realpathCacheKey,
      stringToFlags,
      stringToSymlinkType,
      toUnixTimestamp,
      validateBufferArray,
      validateCpOptions,
      validateOffsetLengthRead,
      validateOffsetLengthWrite,
      validatePath,
      validatePosition,
      validateReadFileBufferOptions,
      validateRmOptions,
      validateRmOptionsSync,
      validateRmdirOptions,
      validateStringAfterArrayBufferView,
      vfsState,
      warnOnNonPortableTemplate,
    } = require('internal/fs/utils');
    const {
      CHAR_FORWARD_SLASH,
      CHAR_BACKWARD_SLASH,
    } = require('internal/constants');
    const {
      isInt32,
      parseFileMode,
      validateAbortSignal,
      validateBoolean,
      validateBuffer,
      validateEncoding,
      validateFunction,
      validateInteger,
      validateObject,
      validateOneOf,
      validateString,
      kValidateObjectAllowNullable,
    } = require('internal/validators');

    const permission = require('internal/process/permission');

    let fs;

    let cpFn;
    let cpSyncFn;
    let promises = null;
    let ReadStream;
    let WriteStream;
    let rimraf;
    let kResistStopPropagation;
    let ReadFileContext;

    let FileReadStream;
    let FileWriteStream;
    let Utf8Stream;

    function lazyLoadUtf8Stream() {
      Utf8Stream ??= require('internal/streams/fast-utf8-stream');
    }

    function makeCallback(cb) {
      validateFunction(cb, 'cb');

      return (...args) => ReflectApply(cb, this, args);
    }

    function makeStatsCallback(cb) {
      validateFunction(cb, 'cb');

      return (err, stats) => {
        if (err) return cb(err);
        if (stats === undefined && err === null) return cb(null, undefined);
        cb(err, getStatsFromBinding(stats));
      };
    }

    const isFd = isInt32;

    function vfsResult(promise, callback) {
      if (promise === undefined) return false;
      PromisePrototypeThen(promise, (result) => callback(null, result), callback);
      return true;
    }

    function vfsVoid(promise, callback) {
      if (promise === undefined) return false;
      PromisePrototypeThen(promise, () => callback(null), callback);
      return true;
    }

    function isFileType(stats, fileType) {

      let mode = stats[1];
      if (typeof mode === 'bigint')
        mode = Number(mode);
      return (mode & S_IFMT) === fileType;
    }

    function access(path, mode, callback) {
      if (typeof mode === 'function') {
        callback = mode;
        mode = F_OK;
      }

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.access(path, mode), callback)) return;

      path = getValidatedPath(path);
      callback = makeCallback(callback);

      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.access(path, mode, req);
    }

    function accessSync(path, mode) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.accessSync(path, mode);
        if (result !== undefined) return;
      }
      binding.access(getValidatedPath(path), mode);
    }

    function exists(path, callback) {
      validateFunction(callback, 'cb');

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.existsSync(path);
        if (result !== undefined) {
          process.nextTick(callback, result);
          return;
        }
      }

      function suppressedCallback(err) {
        callback(!err);
      }

      try {
        fs.access(path, F_OK, suppressedCallback);
      } catch {
        return callback(false);
      }
    }

    ObjectDefineProperty(exists, kCustomPromisifiedSymbol, {
      __proto__: null,
      value: function exists(path) {
        return new Promise((resolve) => fs.exists(path, resolve));
      },
    });

    let showExistsDeprecation = true;

    function existsSync(path) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.existsSync(path);
        if (result !== undefined) return result;
      }
      try {
        path = getValidatedPath(path);
      } catch (err) {
        if (showExistsDeprecation && err?.code === 'ERR_INVALID_ARG_TYPE') {
          process.emitWarning(
            'Passing invalid argument types to fs.existsSync is deprecated', 'DeprecationWarning', 'DEP0187',
          );
          showExistsDeprecation = false;
        }
        return false;
      }

      return binding.existsSync(path);
    }

    function readFileAfterOpen(err, fd) {
      const context = this.context;

      if (err) {
        context.callback(err);
        return;
      }

      context.fd = fd;

      const req = new FSReqCallback();
      req.oncomplete = readFileAfterStat;
      req.context = context;
      binding.fstat(fd, false, req);
    }

    function readFileAfterStat(err, stats) {
      const context = this.context;

      if (err)
        return context.close(err);

      const size = context.size = isFileType(stats, S_IFREG) ? stats[8] : 0;

      if (size > kIoMaxLength) {
        err = new ERR_FS_FILE_TOO_LARGE(size);
        return context.close(err);
      }

      try {
        context.prepare();
      } catch (err) {
        return context.close(err);
      }
      context.read();
    }

    function checkAborted(signal, callback) {
      if (signal?.aborted) {
        callback(new AbortError(undefined, { cause: signal.reason }));
        return true;
      }
      return false;
    }

    function bindSignalToReq(req, signal, callback) {
      if (!signal) {
        req.oncomplete = callback;
        return;
      }
      let aborted = false;
      const onAbort = () => {
        aborted = true;
        req.cancel();
        callback(new AbortError(undefined, { cause: signal.reason }));
      };
      kResistStopPropagation ??= require('internal/event_target').kResistStopPropagation;
      signal.addEventListener('abort', onAbort, { __proto__: null, [kResistStopPropagation]: true });
      req.oncomplete = function(err, result) {
        signal.removeEventListener('abort', onAbort);
        if (aborted) return;
        callback(err, result);
      };
    }

    function readFile(path, options, callback) {
      callback ||= options;
      validateFunction(callback, 'cb');

      const h = vfsState.handlers;
      if (h !== null) {
        const opts = typeof options === 'function' ? undefined : options;
        if (checkAborted(opts?.signal, callback)) return;
        if (vfsResult(h.readFile(path, opts), callback)) return;
      }

      options = getOptions(options, { flag: 'r' });
      validateReadFileBufferOptions(options);
      ReadFileContext ??= require('internal/fs/read/context');
      const context = new ReadFileContext(callback, options);
      context.isUserFd = isFd(path);

      if (options.signal) {
        context.signal = options.signal;
      }
      if (context.isUserFd) {
        process.nextTick(function tick(context) {
          FunctionPrototypeCall(readFileAfterOpen, { context }, null, path);
        }, context);
        return;
      }

      if (checkAborted(options.signal, callback))
        return;

      const flagsNumber = stringToFlags(options.flag, 'options.flag');
      path = getValidatedPath(path);
      if (options.buffer === undefined) {

        const job = new ReadFileJob(path, flagsNumber, kReadFileBufferLength, true);
        job.context = context;
        job.ondone = readFileAfterOneShot;
        const accessError = job.run(path);
        if (accessError !== undefined) {

          callback(accessError);
        }
        return;
      }
      const req = new FSReqCallback();
      req.context = context;
      req.oncomplete = readFileAfterOpen;
      binding.open(path, flagsNumber, 0o666, req);
    }

    function readFileAfterOneShot(err, buffer, fd, size, closeErr) {
      const context = this.context;
      if (err) {
        context.callback(err);
        return;
      }
      if (fd !== -1) {

        context.fd = fd;
        context.size = size;
        if (size > kIoMaxLength) {
          return context.close(new ERR_FS_FILE_TOO_LARGE(size));
        }
        try {
          context.prepare();
        } catch (err) {
          return context.close(err);
        }
        context.read();
        return;
      }
      if (closeErr) {
        context.callback(closeErr);
        return;
      }
      if (context.signal?.aborted) {

        context.callback(new AbortError(undefined, { cause: context.signal.reason }));
        return;
      }
      let result = buffer;
      if (context.encoding) {
        try {
          result = buffer.toString(context.encoding);
        } catch (err) {
          context.callback(err);
          return;
        }
      }
      context.callback(null, result);
    }

    function tryStatSync(fd, isUserFd) {
      const stats = binding.fstat(fd, false, undefined, true );
      if (stats === undefined && !isUserFd) {
        fs.closeSync(fd);
      }
      return stats;
    }

    function tryCreateBuffer(size, fd, isUserFd) {
      let threw = true;
      let buffer;
      try {
        if (size > kIoMaxLength) {
          throw new ERR_FS_FILE_TOO_LARGE(size);
        }
        buffer = Buffer.allocUnsafe(size);
        threw = false;
      } finally {
        if (threw && !isUserFd) fs.closeSync(fd);
      }
      return buffer;
    }

    function tryGetReadFileBuffer(options, size, fd, isUserFd) {
      let threw = true;
      let buffer;
      try {
        buffer = getReadFileBuffer(options, size);
        threw = false;
      } finally {
        if (threw && !isUserFd) fs.closeSync(fd);
      }
      return buffer;
    }

    function tryReadSync(fd, isUserFd, buffer, pos, len) {
      let threw = true;
      let bytesRead;
      try {
        bytesRead = fs.readSync(fd, buffer, pos, len);
        threw = false;
      } finally {
        if (threw && !isUserFd) fs.closeSync(fd);
      }
      return bytesRead;
    }

    function tryReadSyncWithUserBuffer(fd, isUserFd, buffer, byteLengthName) {
      let pos = 0;
      let bytesRead = 0;

      while (pos < buffer.byteLength) {
        bytesRead = tryReadSync(fd, isUserFd, buffer, pos, buffer.byteLength - pos);
        pos += bytesRead;

        if (bytesRead === 0) {
          return pos;
        }
      }

      const extraBuffer = tryCreateBuffer(1, fd, isUserFd);
      bytesRead = tryReadSync(fd, isUserFd, extraBuffer, 0, 1);

      if (bytesRead !== 0) {
        if (!isUserFd) {
          fs.closeSync(fd);
        }
        throw new ERR_INVALID_ARG_VALUE(
          byteLengthName,
          buffer.byteLength,
          'is too small to contain the entire file',
        );
      }

      return pos;
    }

    function readFileSync(path, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.readFileSync(path, options);
        if (result !== undefined) return result;
      }
      options = getOptions(options, { flag: 'r' });
      validateReadFileBufferOptions(options);
      const hasUserBuffer = options.buffer !== undefined;

      if ((options.encoding === 'utf8' || options.encoding === 'utf-8') &&
          !hasUserBuffer) {
        if (isInt32(path)) {

          path |= 0;
        } else {
          path = getValidatedPath(path);
        }
        return binding.readFileUtf8(path, stringToFlags(options.flag));
      }

      const isUserFd = isFd(path);
      const fd = isUserFd ? path : fs.openSync(path, options.flag, 0o666);

      const stats = tryStatSync(fd, isUserFd);
      const size = isFileType(stats, S_IFREG) ? stats[8] : 0;
      let pos = 0;
      let buffer;
      let buffers;

      if (hasUserBuffer) {
        buffer = tryGetReadFileBuffer(options, size, fd, isUserFd);
      } else if (size === 0) {
        buffers = [];
      } else {
        buffer = tryCreateBuffer(size, fd, isUserFd);
      }

      let bytesRead;

      if (hasUserBuffer) {
        if (size !== 0) {
          do {
            bytesRead = tryReadSync(fd, isUserFd, buffer, pos, size - pos);
            pos += bytesRead;
          } while (bytesRead !== 0 && pos < size);
        } else {
          pos = tryReadSyncWithUserBuffer(
            fd,
            isUserFd,
            buffer,
            getReadFileBufferByteLengthName(options),
          );
        }
      } else if (size !== 0) {
        do {
          bytesRead = tryReadSync(fd, isUserFd, buffer, pos, size - pos);
          pos += bytesRead;
        } while (bytesRead !== 0 && pos < size);
      } else {
        do {

          buffer = Buffer.allocUnsafe(8192);
          bytesRead = tryReadSync(fd, isUserFd, buffer, 0, 8192);
          if (bytesRead !== 0) {
            ArrayPrototypePush(buffers, buffer.slice(0, bytesRead));
          }
          pos += bytesRead;
        } while (bytesRead !== 0);
      }

      if (!isUserFd)
        fs.closeSync(fd);

      if (hasUserBuffer) {
        buffer = buffer.subarray(0, pos);
      } else if (size === 0) {

        buffer = Buffer.concat(buffers, pos);
      } else if (pos < size) {
        buffer = buffer.slice(0, pos);
      }

      if (options.encoding) buffer = buffer.toString(options.encoding);
      return buffer;
    }

    function defaultCloseCallback(err) {
      if (err != null) throw err;
    }

    function close(fd, callback = defaultCloseCallback) {
      if (callback !== defaultCloseCallback)
        callback = makeCallback(callback);

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.close(fd), callback)) return;

      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.close(fd, req);
    }

    function closeSync(fd) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.closeSync(fd);
        if (result !== undefined) return;
      }
      binding.close(fd);
    }

    function open(path, flags, mode, callback) {
      if (arguments.length < 3) {
        callback = flags;
        flags = 'r';
        mode = 0o666;
      } else if (typeof mode === 'function') {
        callback = mode;
        mode = 0o666;
      } else {
        mode = parseFileMode(mode, 'mode', 0o666);
      }

      const flagsNumber = stringToFlags(flags);

      const h = vfsState.handlers;
      if (h !== null && vfsResult(h.open(path, flagsNumber, mode), callback)) return;

      path = getValidatedPath(path);
      callback = makeCallback(callback);

      const req = new FSReqCallback();
      req.oncomplete = callback;

      binding.open(path, flagsNumber, mode, req);
    }

    function openSync(path, flags, mode) {
      flags = stringToFlags(flags);
      mode = parseFileMode(mode, 'mode', 0o666);
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.openSync(path, flags, mode);
        if (result !== undefined) return result;
      }
      return binding.open(
        getValidatedPath(path),
        flags,
        mode,
      );
    }

    function openAsBlob(path, options = kEmptyObject) {
      validateObject(options, 'options');
      const { type = '' } = options;
      validateString(type, 'options.type');

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.openAsBlob(path, options);
        if (result !== undefined) return PromiseResolve(result);
      }

      path = getValidatedPath(path);
      const { createBlobFromFilePath } = require('internal/blob');
      return PromiseResolve(createBlobFromFilePath(path, { type }));
    }

    function openAsBlobSync(path, options = kEmptyObject) {
      validateObject(options, 'options');
      const { type = '' } = options;
      validateString(type, 'options.type');
      path = getValidatedPath(path);

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.openAsBlobSync(path, options);
        if (result !== undefined) return result;
      }

      const { createBlobFromFilePath } = require('internal/blob');
      return createBlobFromFilePath(path, { type });
    }

    function read(fd, buffer, offsetOrOptions, length, position, callback) {
      fd = getValidatedFd(fd);
      let offset = offsetOrOptions;
      let params = null;
      if (arguments.length <= 4) {
        if (arguments.length === 4) {

          validateObject(offsetOrOptions, 'options', kValidateObjectAllowNullable);
          callback = length;
          params = offsetOrOptions;
        } else if (arguments.length === 3) {

          if (!isArrayBufferView(buffer)) {

            params = buffer;
            ({ buffer = Buffer.alloc(16384) } = params ?? kEmptyObject);
          }
          callback = offsetOrOptions;
        } else {

          callback = buffer;
          buffer = Buffer.alloc(16384);
        }

        if (params !== undefined) {
          validateObject(params, 'options', kValidateObjectAllowNullable);
        }
        ({
          offset = 0,
          length = buffer?.byteLength - offset,
          position = null,
        } = params ?? kEmptyObject);
      }

      validateBuffer(buffer);
      validateFunction(callback, 'cb');

      if (offset == null) {
        offset = 0;
      } else {
        validateInteger(offset, 'offset', 0);
      }

      length |= 0;

      if (position == null) {
        position = -1;
      } else {
        validatePosition(position, 'position', length);
      }

      if (length === 0) {
        return process.nextTick(function tick() {
          callback(null, 0, buffer);
        });
      }

      if (buffer.byteLength === 0) {
        throw new ERR_INVALID_ARG_VALUE('buffer', buffer,
                                        'is empty and cannot be written');
      }

      validateOffsetLengthRead(offset, length, buffer.byteLength);

      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.read(fd, buffer, offset, length, position);
        if (promise !== undefined) {
          PromisePrototypeThen(promise,
                               (bytesRead) => callback(null, bytesRead, buffer), callback);
          return;
        }
      }

      function wrapper(err, bytesRead) {

        callback(err, bytesRead || 0, buffer);
      }

      const req = new FSReqCallback();
      req.oncomplete = wrapper;

      binding.read(fd, buffer, offset, length, position, req);
    }

    ObjectDefineProperty(read, kCustomPromisifyArgsSymbol,
                         { __proto__: null, value: ['bytesRead', 'buffer'], enumerable: false });

    function readSync(fd, buffer, offsetOrOptions, length, position) {
      validateBuffer(buffer);

      let offset = offsetOrOptions;
      if (arguments.length <= 3 || typeof offsetOrOptions === 'object') {
        if (offsetOrOptions !== undefined) {
          validateObject(offsetOrOptions, 'options', kValidateObjectAllowNullable);
        }

        ({
          offset = 0,
          length = buffer.byteLength - offset,
          position = null,
        } = offsetOrOptions ?? kEmptyObject);
      }

      if (offset === undefined) {
        offset = 0;
      } else {
        validateInteger(offset, 'offset', 0);
      }

      length |= 0;

      if (position == null) {
        position = -1;
      } else {
        validatePosition(position, 'position', length);
      }

      if (length === 0) {
        return 0;
      }

      if (buffer.byteLength === 0) {
        throw new ERR_INVALID_ARG_VALUE('buffer', buffer,
                                        'is empty and cannot be written');
      }

      validateOffsetLengthRead(offset, length, buffer.byteLength);

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.readSync(fd, buffer, offset, length, position);
        if (result !== undefined) return result;
      }

      return binding.read(fd, buffer, offset, length, position);
    }

    function readv(fd, buffers, position, callback) {
      function wrapper(err, read) {
        callback(err, read || 0, buffers);
      }

      fd = getValidatedFd(fd);
      validateBufferArray(buffers);
      callback ||= position;
      validateFunction(callback, 'cb');

      if (typeof position !== 'number')
        position = null;

      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.readv(fd, buffers, position);
        if (promise !== undefined) {
          PromisePrototypeThen(promise,
                               (read) => callback(null, read, buffers), callback);
          return;
        }
      }

      const req = new FSReqCallback();
      req.oncomplete = wrapper;

      binding.readBuffers(fd, buffers, position, req);
    }

    ObjectDefineProperty(readv, kCustomPromisifyArgsSymbol,
                         { __proto__: null, value: ['bytesRead', 'buffers'], enumerable: false });

    function readvSync(fd, buffers, position) {
      validateBufferArray(buffers);

      if (typeof position !== 'number')
        position = null;

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.readvSync(fd, buffers, position);
        if (result !== undefined) return result;
      }

      return binding.readBuffers(fd, buffers, position);
    }

    function write(fd, buffer, offsetOrOptions, length, position, callback) {
      function wrapper(err, written) {

        callback(err, written || 0, buffer);
      }

      fd = getValidatedFd(fd);
      let offset = offsetOrOptions;
      if (isArrayBufferView(buffer)) {
        callback ||= position || length || offset;
        validateFunction(callback, 'cb');

        if (typeof offset === 'object') {
          ({
            offset = 0,
            length = buffer.byteLength - offset,
            position = null,
          } = offsetOrOptions ?? kEmptyObject);
        }

        if (offset == null || typeof offset === 'function') {
          offset = 0;
        } else {
          validateInteger(offset, 'offset', 0);
        }
        if (typeof length !== 'number')
          length = buffer.byteLength - offset;
        if (typeof position !== 'number')
          position = null;
        validateOffsetLengthWrite(offset, length, buffer.byteLength);

        const h = vfsState.handlers;
        if (h !== null) {
          const promise = h.write(fd, buffer, offset, length, position);
          if (promise !== undefined) {
            PromisePrototypeThen(promise,
                                 (bytesWritten) => callback(null, bytesWritten, buffer), callback);
            return;
          }
        }

        const req = new FSReqCallback();
        req.oncomplete = wrapper;
        binding.writeBuffer(fd, buffer, offset, length, position, req);
        return;
      }

      validateStringAfterArrayBufferView(buffer, 'buffer');

      if (typeof position !== 'function') {
        if (typeof offset === 'function') {
          position = offset;
          offset = null;
        } else {
          position = length;
        }
        length = 'utf8';
      }

      const str = buffer;
      validateEncoding(str, length);
      callback = position;
      validateFunction(callback, 'cb');

      const h = vfsState.handlers;
      if (h !== null) {
        const bufAsBuffer = Buffer.from(str, length);
        const promise = h.write(fd, bufAsBuffer, 0, bufAsBuffer.length, offset);
        if (promise !== undefined) {
          PromisePrototypeThen(promise,
                               (bytesWritten) => callback(null, bytesWritten, buffer), callback);
          return;
        }
      }

      const req = new FSReqCallback();
      req.oncomplete = wrapper;
      binding.writeString(fd, str, offset, length, req);
    }

    ObjectDefineProperty(write, kCustomPromisifyArgsSymbol,
                         { __proto__: null, value: ['bytesWritten', 'buffer'], enumerable: false });

    function writeSync(fd, buffer, offsetOrOptions, length, position) {
      const ctx = {};
      let result;

      let offset = offsetOrOptions;
      if (isArrayBufferView(buffer)) {
        if (typeof offset === 'object') {
          ({
            offset = 0,
            length = buffer.byteLength - offset,
            position = null,
          } = offsetOrOptions ?? kEmptyObject);
        }
        if (position === undefined)
          position = null;
        if (offset == null) {
          offset = 0;
        } else {
          validateInteger(offset, 'offset', 0);
        }
        if (typeof length !== 'number')
          length = buffer.byteLength - offset;
        validateOffsetLengthWrite(offset, length, buffer.byteLength);

        const h = vfsState.handlers;
        if (h !== null) {
          const vfsResult = h.writeSync(fd, buffer, offset, length, position);
          if (vfsResult !== undefined) return vfsResult;
        }

        result = binding.writeBuffer(fd, buffer, offset, length, position,
                                     undefined, ctx);
      } else {
        validateStringAfterArrayBufferView(buffer, 'buffer');
        validateEncoding(buffer, length);

        if (offset === undefined)
          offset = null;

        const h = vfsState.handlers;
        if (h !== null) {
          const bufAsBuffer = Buffer.from(buffer, length);
          const vfsResult = h.writeSync(fd, bufAsBuffer, 0, bufAsBuffer.length, offset);
          if (vfsResult !== undefined) return vfsResult;
        }

        result = binding.writeString(fd, buffer, offset, length,
                                     undefined, ctx);
      }
      handleErrorFromBinding(ctx);
      return result;
    }

    function writev(fd, buffers, position, callback) {
      function wrapper(err, written) {
        callback(err, written || 0, buffers);
      }

      fd = getValidatedFd(fd);
      validateBufferArray(buffers);
      callback ||= position;
      validateFunction(callback, 'cb');

      if (buffers.length === 0) {
        process.nextTick(callback, null, 0, buffers);
        return;
      }

      if (typeof position !== 'number')
        position = null;

      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.writev(fd, buffers, position);
        if (promise !== undefined) {
          PromisePrototypeThen(promise,
                               (written) => callback(null, written, buffers), callback);
          return;
        }
      }

      const req = new FSReqCallback();
      req.oncomplete = wrapper;

      binding.writeBuffers(fd, buffers, position, req);
    }

    ObjectDefineProperty(writev, kCustomPromisifyArgsSymbol, {
      __proto__: null,
      value: ['bytesWritten', 'buffer'],
      enumerable: false,
    });

    function writevSync(fd, buffers, position) {
      validateBufferArray(buffers);

      if (buffers.length === 0) {
        return 0;
      }

      if (typeof position !== 'number')
        position = null;

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.writevSync(fd, buffers, position);
        if (result !== undefined) return result;
      }

      return binding.writeBuffers(fd, buffers, position);
    }

    function rename(oldPath, newPath, callback) {
      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.rename(oldPath, newPath), callback)) return;

      callback = makeCallback(callback);
      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.rename(
        getValidatedPath(oldPath, 'oldPath'),
        getValidatedPath(newPath, 'newPath'),
        req,
      );
    }

    function renameSync(oldPath, newPath) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.renameSync(oldPath, newPath);
        if (result !== undefined) return;
      }
      binding.rename(
        getValidatedPath(oldPath, 'oldPath'),
        getValidatedPath(newPath, 'newPath'),
      );
    }

    function truncate(path, len, callback) {
      if (typeof len === 'function') {
        callback = len;
        len = 0;
      } else if (len === undefined) {
        len = 0;
      }

      validateInteger(len, 'len');
      len = MathMax(0, len);
      validateFunction(callback, 'cb');

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.truncate(path, len), callback)) return;

      fs.open(path, 'r+', (er, fd) => {
        if (er) return callback(er);
        const req = new FSReqCallback();
        req.oncomplete = function oncomplete(er) {
          fs.close(fd, (er2) => {
            callback(aggregateTwoErrors(er2, er));
          });
        };
        binding.ftruncate(fd, len, req);
      });
    }

    function truncateSync(path, len) {
      if (len === undefined) {
        len = 0;
      }

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.truncateSync(path, len);
        if (result !== undefined) return;
      }

      const fd = fs.openSync(path, 'r+');
      try {
        fs.ftruncateSync(fd, len);
      } finally {
        fs.closeSync(fd);
      }
    }

    function ftruncate(fd, len = 0, callback) {
      if (typeof len === 'function') {
        callback = len;
        len = 0;
      }
      validateInteger(len, 'len');
      len = MathMax(0, len);
      callback = makeCallback(callback);

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.ftruncate(fd, len), callback)) return;

      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.ftruncate(fd, len, req);
    }

    function ftruncateSync(fd, len = 0) {
      validateInteger(len, 'len');

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.ftruncateSync(fd, len < 0 ? 0 : len);
        if (result !== undefined) return;
      }

      binding.ftruncate(fd, len < 0 ? 0 : len);
    }

    function lazyLoadCp() {
      if (cpFn === undefined) {
        ({ cpFn } = require('internal/fs/cp/cp'));
        cpFn = require('util').callbackify(cpFn);
        ({ cpSyncFn } = require('internal/fs/cp/cp-sync'));
      }
    }

    function lazyLoadRimraf() {
      if (rimraf === undefined)
        ({ rimraf } = require('internal/fs/rimraf'));
    }

    function rmdir(path, options, callback) {
      if (typeof options === 'function') {
        callback = options;
        options = undefined;
      }

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.rmdir(path), callback)) return;

      if (options?.recursive !== undefined) {

        throw new ERR_INVALID_ARG_VALUE(
          'options.recursive',
          options.recursive,
          'is no longer supported',
        );
      }

      callback = makeCallback(callback);
      path = getValidatedPath(path);

      validateRmdirOptions(options);
      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.rmdir(path, req);
    }

    function rmdirSync(path, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.rmdirSync(path);
        if (result !== undefined) return;
      }
      path = getValidatedPath(path);

      if (options?.recursive !== undefined) {
        throw new ERR_INVALID_ARG_VALUE(
          'options.recursive',
          options.recursive,
          'is no longer supported',
        );
      }

      validateRmdirOptions(options);
      binding.rmdir(path);
    }

    function rm(path, options, callback) {
      if (typeof options === 'function') {
        callback = options;
        options = undefined;
      }

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.rm(path, options), callback)) return;

      path = getValidatedPath(path);

      validateRmOptions(path, options, false, (err, options) => {
        if (err) {
          return callback(err);
        }
        lazyLoadRimraf();
        return rimraf(path, options, callback);
      });
    }

    function rmSync(path, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.rmSync(path, options);
        if (result !== undefined) return;
      }
      const opts = validateRmOptionsSync(path, options, false);
      return binding.rmSync(getValidatedPath(path), opts.maxRetries, opts.recursive, opts.retryDelay);
    }

    function fdatasync(fd, callback) {
      callback = makeCallback(callback);

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.fdatasync(fd), callback)) return;

      const req = new FSReqCallback();
      req.oncomplete = callback;

      if (permission.isEnabled()) {
        callback(new ERR_ACCESS_DENIED('fdatasync API is disabled when Permission Model is enabled.'));
        return;
      }
      binding.fdatasync(fd, req);
    }

    function fdatasyncSync(fd) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.fdatasyncSync(fd);
        if (result !== undefined) return;
      }

      if (permission.isEnabled()) {
        throw new ERR_ACCESS_DENIED('fdatasync API is disabled when Permission Model is enabled.');
      }
      binding.fdatasync(fd);
    }

    function fsync(fd, callback) {
      callback = makeCallback(callback);

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.fsync(fd), callback)) return;

      const req = new FSReqCallback();
      req.oncomplete = callback;
      if (permission.isEnabled()) {
        callback(new ERR_ACCESS_DENIED('fsync API is disabled when Permission Model is enabled.'));
        return;
      }
      binding.fsync(fd, req);
    }

    function fsyncSync(fd) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.fsyncSync(fd);
        if (result !== undefined) return;
      }

      if (permission.isEnabled()) {
        throw new ERR_ACCESS_DENIED('fsync API is disabled when Permission Model is enabled.');
      }
      binding.fsync(fd);
    }

    function mkdir(path, options, callback) {
      if (typeof options === 'function') {
        callback = options;
        options = undefined;
      }

      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.mkdir(path, options);
        if (promise !== undefined) {
          PromisePrototypeThen(promise, (r) => callback(null, r.result), callback);
          return;
        }
      }

      let mode = 0o777;
      let recursive = false;
      if (typeof options === 'number' || typeof options === 'string') {
        mode = parseFileMode(options, 'mode');
      } else if (options) {
        if (options.recursive !== undefined) {
          recursive = options.recursive;
          validateBoolean(recursive, 'options.recursive');
        }
        if (options.mode !== undefined) {
          mode = parseFileMode(options.mode, 'options.mode');
        }
      }
      callback = makeCallback(callback);

      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.mkdir(
        getValidatedPath(path),
        mode,
        recursive,
        req,
      );
    }

    function mkdirSync(path, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const vfsResult = h.mkdirSync(path, options);
        if (vfsResult !== undefined) return vfsResult.result;
      }
      let mode = 0o777;
      let recursive = false;
      if (typeof options === 'number' || typeof options === 'string') {
        mode = parseFileMode(options, 'mode');
      } else if (options) {
        if (options.recursive !== undefined) {
          recursive = options.recursive;
          validateBoolean(recursive, 'options.recursive');
        }
        if (options.mode !== undefined) {
          mode = parseFileMode(options.mode, 'options.mode');
        }
      }

      const result = binding.mkdir(
        getValidatedPath(path),
        mode,
        recursive,
      );

      if (recursive) {
        return result;
      }
    }

    function readdirRecursive(basePath, options, callback) {
      if (permission.isEnabled()) {
        readdirRecursiveWithPermissionModel(basePath, options, callback);
        return;
      }
      const withFileTypes = !!options.withFileTypes;
      const req = new FSReqCallback();
      req.oncomplete = (err, result) => {
        if (err) {
          callback(err);
          return;
        }
        callback(null, withFileTypes ? getRecursiveDirents(basePath, result) : result);
      };
      binding.readdirRecursive(basePath, options.encoding, withFileTypes, req);
    }

    function readdirRecursiveWithPermissionModel(basePath, options, callback) {
      const { encoding } = options;
      const context = {
        withFileTypes: !!options.withFileTypes,
        results: [],
        dirs: [basePath],
        prefixes: [''],
      };

      let i = 0;

      function read(path, prefix) {
        const req = new FSReqCallback();
        req.oncomplete = (err, result) => {
          if (err) {
            callback(err);
            return;
          }

          try {
            collectRecursiveReaddirResult(path, prefix, result, context);
          } catch (err) {
            callback(err);
            return;
          }

          if (i < context.dirs.length) {
            read(context.dirs[i], context.prefixes[i++]);
          } else {
            callback(null, context.results);
          }
        };

        binding.readdir(path, encoding, true, req);
      }

      read(context.dirs[i], context.prefixes[i++]);
    }

    function readdirSyncRecursive(basePath, options) {
      const withFileTypes = !!options.withFileTypes;
      if (permission.isEnabled()) {
        const context = {
          withFileTypes,
          results: [],
          dirs: [basePath],
          prefixes: [''],
        };
        for (let i = 0; i < context.dirs.length; i++) {
          const dir = context.dirs[i];
          const result = binding.readdir(dir, options.encoding, true);
          collectRecursiveReaddirResult(dir, context.prefixes[i], result, context);
        }
        return context.results;
      }
      const result = binding.readdirRecursive(basePath, options.encoding, withFileTypes);
      return result !== undefined && withFileTypes ? getRecursiveDirents(basePath, result) : result;
    }

    function readdir(path, options, callback) {
      if (typeof options === 'function') {
        callback = options;
        options = undefined;
      }

      callback = makeCallback(callback);
      options = getOptions(options);
      path = getValidatedPath(path);
      if (options.recursive != null) {
        validateBoolean(options.recursive, 'options.recursive');
      }

      const h = vfsState.handlers;
      if (h !== null && vfsResult(h.readdir(path, options), callback)) return;

      if (options.recursive) {
        readdirRecursive(path, options, callback);
        return;
      }

      const req = new FSReqCallback();
      if (!options.withFileTypes) {
        req.oncomplete = callback;
      } else {
        req.oncomplete = (err, result) => {
          if (err) {
            callback(err);
            return;
          }
          getDirents(path, result, callback);
        };
      }
      binding.readdir(
        path,
        options.encoding,
        !!options.withFileTypes,
        req,
      );
    }

    function readdirSync(path, options) {
      options = getOptions(options);
      path = getValidatedPath(path);
      if (options.recursive != null) {
        validateBoolean(options.recursive, 'options.recursive');
      }

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.readdirSync(path, options);
        if (result !== undefined) return result;
      }

      if (options.recursive) {
        return readdirSyncRecursive(path, options);
      }

      const result = binding.readdir(
        path,
        options.encoding,
        !!options.withFileTypes,
      );

      return result !== undefined && options.withFileTypes ? getDirents(path, result) : result;
    }

    function fstat(fd, options = { __proto__: null, bigint: false }, callback) {
      if (typeof options === 'function') {
        callback = options;
        options = kEmptyObject;
      } else if (options === null || typeof options !== 'object') {
        options = kEmptyObject;
      }

      const h = vfsState.handlers;
      if (h !== null && vfsResult(h.fstat(fd, options), callback)) return;

      callback = makeStatsCallback(callback);

      if (options.signal !== undefined) validateAbortSignal(options.signal, 'options.signal');
      if (checkAborted(options.signal, callback)) return;

      const req = new FSReqCallback(options.bigint);
      bindSignalToReq(req, options.signal, callback);
      binding.fstat(fd, options.bigint, req);
    }

    function lstat(path, options = { __proto__: null, bigint: false }, callback) {
      if (typeof options === 'function') {
        callback = options;
        options = kEmptyObject;
      } else if (options === null || typeof options !== 'object') {
        options = kEmptyObject;
      } else {
        options = getOptions(options, { bigint: false });
      }

      const h = vfsState.handlers;
      if (h !== null && vfsResult(h.lstat(path, options), callback)) return;

      callback = makeStatsCallback(callback);
      path = getValidatedPath(path);
      if (permission.isEnabled() && !permission.has('fs.read', path) &&
          !permission.isAuditMode()) {
        const resource = BufferIsBuffer(path) ? BufferToString(path) : path;
        callback(new ERR_ACCESS_DENIED('Access to this API has been restricted', 'FileSystemRead', resource));
        return;
      }

      if (options.signal !== undefined) validateAbortSignal(options.signal, 'options.signal');
      if (checkAborted(options.signal, callback)) return;

      const req = new FSReqCallback(options.bigint);
      bindSignalToReq(req, options.signal, callback);
      binding.lstat(path, options.bigint, req);
    }

    function stat(path, options = { __proto__: null, bigint: false, throwIfNoEntry: true }, callback) {
      if (typeof options === 'function') {
        callback = options;
        options = kEmptyObject;
      } else if (options === null || typeof options !== 'object') {
        options = kEmptyObject;
      } else {
        options = getOptions(options, { bigint: false });
      }

      const h = vfsState.handlers;
      if (h !== null && vfsResult(h.stat(path, options), callback)) return;

      callback = makeStatsCallback(callback);
      path = getValidatedPath(path);

      if (options.signal !== undefined) validateAbortSignal(options.signal, 'options.signal');
      if (checkAborted(options.signal, callback)) return;

      const req = new FSReqCallback(options.bigint);
      bindSignalToReq(req, options.signal, callback);
      binding.stat(path, options.bigint, req, options.throwIfNoEntry);
    }

    function statfs(path, options = { __proto__: null, bigint: false }, callback) {
      if (typeof options === 'function') {
        callback = options;
        options = kEmptyObject;
      }
      validateFunction(callback, 'cb');

      const h = vfsState.handlers;
      if (h !== null) {
        let result;
        try {
          result = h.statfsSync(path, options);
        } catch (err) {
          process.nextTick(callback, err);
          return;
        }
        if (result !== undefined) {
          process.nextTick(callback, null, result);
          return;
        }
      }

      path = getValidatedPath(path);
      const req = new FSReqCallback(options.bigint);
      req.oncomplete = (err, stats) => {
        if (err) {
          return callback(err);
        }

        callback(err, getStatFsFromBinding(stats));
      };
      binding.statfs(path, options.bigint, req);
    }

    function fstatSync(fd, options = { __proto__: null, bigint: false }) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.fstatSync(fd);
        if (result !== undefined) return result;
      }
      const stats = binding.fstat(fd, options.bigint, undefined, false);
      if (stats === undefined) {
        return;
      }
      return getStatsFromBinding(stats);
    }

    function lstatSync(path, options = { __proto__: null, bigint: false, throwIfNoEntry: true }) {
      const h = vfsState.handlers;
      if (h !== null) {
        try {
          const result = h.lstatSync(path, options);
          if (result !== undefined) return result;
        } catch (err) {
          if (err?.code === 'ENOENT' && options?.throwIfNoEntry === false) return;
          throw err;
        }
      }
      path = getValidatedPath(path);
      if (permission.isEnabled() && !permission.has('fs.read', path) &&
          !permission.isAuditMode()) {
        const resource = BufferIsBuffer(path) ? BufferToString(path) : path;
        throw new ERR_ACCESS_DENIED('Access to this API has been restricted', 'FileSystemRead', resource);
      }
      const stats = binding.lstat(
        path,
        options.bigint,
        undefined,
        options.throwIfNoEntry,
      );

      if (stats === undefined) {
        return;
      }
      return getStatsFromBinding(stats);
    }

    function statSync(path, options = { __proto__: null, bigint: false, throwIfNoEntry: true }) {
      const h = vfsState.handlers;
      if (h !== null) {
        try {
          const result = h.statSync(path, options);
          if (result !== undefined) return result;
        } catch (err) {
          if (err?.code === 'ENOENT' && options?.throwIfNoEntry === false) return undefined;
          throw err;
        }
      }
      const stats = binding.stat(
        getValidatedPath(path),
        options.bigint,
        undefined,
        options.throwIfNoEntry,
      );
      if (stats === undefined) {
        return undefined;
      }
      return getStatsFromBinding(stats);
    }

    function statfsSync(path, options = { __proto__: null, bigint: false }) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.statfsSync(path, options);
        if (result !== undefined) return result;
      }

      const stats = binding.statfs(getValidatedPath(path), options.bigint);
      return getStatFsFromBinding(stats);
    }

    function readlink(path, options, callback) {
      if (typeof options === 'function') {
        callback = options;
        options = undefined;
      }

      const h = vfsState.handlers;
      if (h !== null && vfsResult(h.readlink(path, options), callback)) return;

      callback = makeCallback(callback);
      options = getOptions(options);
      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.readlink(getValidatedPath(path), options.encoding, req);
    }

    function readlinkSync(path, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.readlinkSync(path, options);
        if (result !== undefined) return result;
      }
      options = getOptions(options);
      return binding.readlink(getValidatedPath(path), options.encoding);
    }

    function symlink(target, path, type, callback) {
      if (callback === undefined) {
        callback = makeCallback(type);
        type = undefined;
      } else {
        validateOneOf(type, 'type', ['dir', 'file', 'junction', null, undefined]);
      }

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.symlink(target, path, type), callback)) return;

      if (permission.isEnabled() && !permission.has('fs') &&
          !permission.isAuditMode()) {
        callback(new ERR_ACCESS_DENIED('fs.symlink API requires full fs.read and fs.write permissions.'));
        return;
      }

      target = getValidatedPath(target, 'target');
      path = getValidatedPath(path);

      if (isWindows && type == null) {
        let absoluteTarget;
        try {

          absoluteTarget = pathModule.resolve(path, '..', target);
        } catch {

        }
        if (absoluteTarget !== undefined) {
          stat(absoluteTarget, (err, stat) => {
            const resolvedType = !err && stat.isDirectory() ? 'dir' : 'file';
            const resolvedFlags = stringToSymlinkType(resolvedType);
            const destination = preprocessSymlinkDestination(target,
                                                             resolvedType,
                                                             path);

            const req = new FSReqCallback();
            req.oncomplete = callback;
            binding.symlink(
              destination,
              path,
              resolvedFlags,
              req,
            );
          });
          return;
        }
      }

      const destination = preprocessSymlinkDestination(target, type, path);

      const flags = stringToSymlinkType(type);
      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.symlink(destination, path, flags, req);
    }

    function symlinkSync(target, path, type) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.symlinkSync(target, path, type);
        if (result !== undefined) return;
      }
      validateOneOf(type, 'type', ['dir', 'file', 'junction', null, undefined]);
      if (isWindows && type == null) {
        const absoluteTarget = pathModule.resolve(`${path}`, '..', `${target}`);
        if (statSync(absoluteTarget, { throwIfNoEntry: false })?.isDirectory()) {
          type = 'dir';
        }
      }

      if (permission.isEnabled() && !permission.has('fs') &&
          !permission.isAuditMode()) {
        throw new ERR_ACCESS_DENIED('fs.symlink API requires full fs.read and fs.write permissions.');
      }

      target = getValidatedPath(target, 'target');
      path = getValidatedPath(path);

      binding.symlink(
        preprocessSymlinkDestination(target, type, path),
        path,
        stringToSymlinkType(type),
      );
    }

    function link(existingPath, newPath, callback) {
      callback = makeCallback(callback);

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.link(existingPath, newPath), callback)) return;

      existingPath = getValidatedPath(existingPath, 'existingPath');
      newPath = getValidatedPath(newPath, 'newPath');

      const req = new FSReqCallback();
      req.oncomplete = callback;

      binding.link(existingPath, newPath, req);
    }

    function linkSync(existingPath, newPath) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.linkSync(existingPath, newPath);
        if (result !== undefined) return;
      }

      existingPath = getValidatedPath(existingPath, 'existingPath');
      newPath = getValidatedPath(newPath, 'newPath');

      binding.link(
        existingPath,
        newPath,
      );
    }

    function unlink(path, callback) {
      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.unlink(path), callback)) return;

      callback = makeCallback(callback);
      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.unlink(getValidatedPath(path), req);
    }

    function unlinkSync(path) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.unlinkSync(path);
        if (result !== undefined) return;
      }
      binding.unlink(getValidatedPath(path));
    }

    function fchmod(fd, mode, callback) {
      mode = parseFileMode(mode, 'mode');
      callback = makeCallback(callback);

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.fchmod(fd, mode), callback)) return;

      if (permission.isEnabled()) {
        callback(new ERR_ACCESS_DENIED('fchmod API is disabled when Permission Model is enabled.'));
        return;
      }

      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.fchmod(fd, mode, req);
    }

    function fchmodSync(fd, mode) {
      mode = parseFileMode(mode, 'mode');

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.fchmodSync(fd, mode);
        if (result !== undefined) return;
      }

      if (permission.isEnabled()) {
        throw new ERR_ACCESS_DENIED('fchmod API is disabled when Permission Model is enabled.');
      }
      binding.fchmod(fd, mode);
    }

    function lchmod(path, mode, callback) {
      validateFunction(callback, 'cb');
      mode = parseFileMode(mode, 'mode');

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.lchmod(path, mode), callback)) return;

      fs.open(path, O_WRONLY | O_SYMLINK, (err, fd) => {
        if (err) {
          callback(err);
          return;
        }

        fs.fchmod(fd, mode, (err) => {
          fs.close(fd, (err2) => {
            callback(aggregateTwoErrors(err2, err));
          });
        });
      });
    }

    function lchmodSync(path, mode) {
      const fd = fs.openSync(path, O_WRONLY | O_SYMLINK);

      try {
        fs.fchmodSync(fd, mode);
      } finally {
        fs.closeSync(fd);
      }
    }

    function chmod(path, mode, callback) {
      path = getValidatedPath(path);
      mode = parseFileMode(mode, 'mode');
      callback = makeCallback(callback);

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.chmod(path, mode), callback)) return;

      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.chmod(path, mode, req);
    }

    function chmodSync(path, mode) {
      path = getValidatedPath(path);
      mode = parseFileMode(mode, 'mode');

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.chmodSync(path, mode);
        if (result !== undefined) return;
      }

      binding.chmod(path, mode);
    }

    function lchown(path, uid, gid, callback) {
      callback = makeCallback(callback);
      path = getValidatedPath(path);
      validateInteger(uid, 'uid', -1, kMaxUserId);
      validateInteger(gid, 'gid', -1, kMaxUserId);

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.lchown(path, uid, gid), callback)) return;

      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.lchown(path, uid, gid, req);
    }

    function lchownSync(path, uid, gid) {
      path = getValidatedPath(path);
      validateInteger(uid, 'uid', -1, kMaxUserId);
      validateInteger(gid, 'gid', -1, kMaxUserId);

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.lchownSync(path, uid, gid);
        if (result !== undefined) return;
      }

      binding.lchown(path, uid, gid);
    }

    function fchown(fd, uid, gid, callback) {
      validateInteger(uid, 'uid', -1, kMaxUserId);
      validateInteger(gid, 'gid', -1, kMaxUserId);
      callback = makeCallback(callback);

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.fchown(fd), callback)) return;

      if (permission.isEnabled()) {
        callback(new ERR_ACCESS_DENIED('fchown API is disabled when Permission Model is enabled.'));
        return;
      }

      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.fchown(fd, uid, gid, req);
    }

    function fchownSync(fd, uid, gid) {
      validateInteger(uid, 'uid', -1, kMaxUserId);
      validateInteger(gid, 'gid', -1, kMaxUserId);

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.fchownSync(fd);
        if (result !== undefined) return;
      }

      if (permission.isEnabled()) {
        throw new ERR_ACCESS_DENIED('fchown API is disabled when Permission Model is enabled.');
      }

      binding.fchown(fd, uid, gid);
    }

    function chown(path, uid, gid, callback) {
      callback = makeCallback(callback);
      path = getValidatedPath(path);
      validateInteger(uid, 'uid', -1, kMaxUserId);
      validateInteger(gid, 'gid', -1, kMaxUserId);

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.chown(path, uid, gid), callback)) return;

      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.chown(path, uid, gid, req);
    }

    function chownSync(path, uid, gid) {
      path = getValidatedPath(path);
      validateInteger(uid, 'uid', -1, kMaxUserId);
      validateInteger(gid, 'gid', -1, kMaxUserId);

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.chownSync(path, uid, gid);
        if (result !== undefined) return;
      }

      binding.chown(path, uid, gid);
    }

    function utimes(path, atime, mtime, callback) {
      callback = makeCallback(callback);
      path = getValidatedPath(path);
      atime = toUnixTimestamp(atime);
      mtime = toUnixTimestamp(mtime);

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.utimes(path, atime, mtime), callback)) return;

      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.utimes(path, atime, mtime, req);
    }

    function utimesSync(path, atime, mtime) {
      path = getValidatedPath(path);
      atime = toUnixTimestamp(atime);
      mtime = toUnixTimestamp(mtime);

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.utimesSync(path, atime, mtime);
        if (result !== undefined) return;
      }

      binding.utimes(path, atime, mtime);
    }

    function futimes(fd, atime, mtime, callback) {
      atime = toUnixTimestamp(atime, 'atime');
      mtime = toUnixTimestamp(mtime, 'mtime');
      callback = makeCallback(callback);

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.futimes(fd, atime, mtime), callback)) return;

      if (permission.isEnabled()) {
        callback(new ERR_ACCESS_DENIED('futimes API is disabled when Permission Model is enabled.'));
        return;
      }

      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.futimes(fd, atime, mtime, req);
    }

    function futimesSync(fd, atime, mtime) {
      atime = toUnixTimestamp(atime, 'atime');
      mtime = toUnixTimestamp(mtime, 'mtime');

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.futimesSync(fd, atime, mtime);
        if (result !== undefined) return;
      }

      if (permission.isEnabled()) {
        throw new ERR_ACCESS_DENIED('futimes API is disabled when Permission Model is enabled.');
      }

      binding.futimes(fd, atime, mtime);
    }

    function lutimes(path, atime, mtime, callback) {
      callback = makeCallback(callback);
      path = getValidatedPath(path);
      atime = toUnixTimestamp(atime);
      mtime = toUnixTimestamp(mtime);

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.lutimes(path, atime, mtime), callback)) return;

      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.lutimes(path, atime, mtime, req);
    }

    function lutimesSync(path, atime, mtime) {
      path = getValidatedPath(path);
      atime = toUnixTimestamp(atime);
      mtime = toUnixTimestamp(mtime);

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.lutimesSync(path, atime, mtime);
        if (result !== undefined) return;
      }

      binding.lutimes(path, atime, mtime);
    }

    function writeAll(fd, isUserFd, buffer, offset, length, signal, flush, callback) {
      if (signal?.aborted) {
        const abortError = new AbortError(undefined, { cause: signal.reason });
        if (isUserFd) {
          callback(abortError);
        } else {
          fs.close(fd, (err) => {
            callback(aggregateTwoErrors(err, abortError));
          });
        }
        return;
      }

      fs.write(fd, buffer, offset, length, null, (writeErr, written) => {
        if (writeErr) {
          if (isUserFd) {
            callback(writeErr);
          } else {
            fs.close(fd, (err) => {
              callback(aggregateTwoErrors(err, writeErr));
            });
          }
        } else if (written === length) {
          if (!flush) {
            if (isUserFd) {
              callback(null);
            } else {
              fs.close(fd, callback);
            }
          } else {
            fs.fsync(fd, (syncErr) => {
              if (syncErr) {
                if (isUserFd) {
                  callback(syncErr);
                } else {
                  fs.close(fd, (err) => {
                    callback(aggregateTwoErrors(err, syncErr));
                  });
                }
              } else if (isUserFd) {
                callback(null);
              } else {
                fs.close(fd, callback);
              }
            });
          }
        } else {
          offset += written;
          length -= written;
          writeAll(fd, isUserFd, buffer, offset, length, signal, flush, callback);
        }
      });
    }

    function writeFile(path, data, options, callback) {
      callback ||= options;
      validateFunction(callback, 'cb');

      options = getOptions(typeof options === 'function' ? null : options, {
        encoding: 'utf8',
        mode: 0o666,
        flag: 'w',
        flush: false,
      });
      const flush = options.flush ?? false;
      validateBoolean(flush, 'options.flush');
      parseFileMode(options.mode, 'mode', 0o666);

      const h = vfsState.handlers;
      if (h !== null) {
        if (checkAborted(options.signal, callback)) return;
        if (vfsVoid(h.writeFile(path, data, options), callback)) return;
      }

      const flag = options.flag || 'w';

      if (!isArrayBufferView(data)) {
        validateStringAfterArrayBufferView(data, 'data');
        data = Buffer.from(data, options.encoding || 'utf8');
      }

      if (isFd(path)) {
        const isUserFd = true;
        const signal = options.signal;
        writeAll(path, isUserFd, data, 0, data.byteLength, signal, flush, callback);
        return;
      }

      if (checkAborted(options.signal, callback))
        return;

      if (!flush) {

        const signal = options.signal;
        path = getValidatedPath(path);
        const job = new WriteFileJob(path, stringToFlags(flag, 'options.flag'),
                                     parseFileMode(options.mode, 'mode', 0o666), data);
        job.ondone = signal == null ? callback : (err) => {

          callback(signal.aborted && !err ? new AbortError(undefined, { cause: signal.reason }) : err);
        };
        const accessError = job.run(path);
        if (accessError !== undefined) {
          callback(accessError);
        }
        return;
      }

      fs.open(path, flag, options.mode, (openErr, fd) => {
        if (openErr) {
          callback(openErr);
        } else {
          const isUserFd = false;
          const signal = options.signal;
          writeAll(fd, isUserFd, data, 0, data.byteLength, signal, flush, callback);
        }
      });
    }

    function writeFileSync(path, data, options) {
      options = getOptions(options, {
        encoding: 'utf8',
        mode: 0o666,
        flag: 'w',
        flush: false,
      });
      const flush = options.flush ?? false;
      validateBoolean(flush, 'options.flush');
      parseFileMode(options.mode, 'mode', 0o666);

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.writeFileSync(path, data, options);
        if (result !== undefined) return;
      }

      const flag = options.flag || 'w';

      if (typeof data === 'string' && (options.encoding === 'utf8' || options.encoding === 'utf-8')) {
        if (isInt32(path)) {

          path |= 0;
        } else {
          path = getValidatedPath(path);
        }

        return binding.writeFileUtf8(
          path,
          data,
          stringToFlags(flag),
          parseFileMode(options.mode, 'mode', 0o666),
        );
      }

      if (!isArrayBufferView(data)) {
        validateStringAfterArrayBufferView(data, 'data');
        data = Buffer.from(data, options.encoding || 'utf8');
      }

      const isUserFd = isFd(path);
      const fd = isUserFd ? path : fs.openSync(path, flag, options.mode);

      let offset = 0;
      let length = data.byteLength;
      try {
        while (length > 0) {
          const written = fs.writeSync(fd, data, offset, length);
          offset += written;
          length -= written;
        }

        if (flush) {
          fs.fsyncSync(fd);
        }
      } finally {
        if (!isUserFd) fs.closeSync(fd);
      }
    }

    function appendFile(path, data, options, callback) {
      callback ||= options;
      validateFunction(callback, 'cb');

      options = getOptions(typeof options === 'function' ? null : options, {
        encoding: 'utf8', mode: 0o666, flag: 'a',
      });
      parseFileMode(options.mode, 'mode', 0o666);

      const h = vfsState.handlers;
      if (h !== null) {
        if (checkAborted(options.signal, callback)) return;
        if (vfsVoid(h.appendFile(path, data, options), callback)) return;
      }

      options = copyObject(options);

      if (!options.flag || isFd(path))
        options.flag = 'a';

      fs.writeFile(path, data, options, callback);
    }

    function appendFileSync(path, data, options) {
      options = getOptions(options, { encoding: 'utf8', mode: 0o666, flag: 'a' });
      parseFileMode(options.mode, 'mode', 0o666);

      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.appendFileSync(path, data, options);
        if (result !== undefined) return;
      }

      options = copyObject(options);

      if (!options.flag || isFd(path))
        options.flag = 'a';

      fs.writeFileSync(path, data, options);
    }

    function watch(filename, options, listener) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.watch(filename, options, listener);
        if (result !== undefined) return result;
      }
      if (typeof options === 'function') {
        listener = options;
      }
      options = getOptions(options);

      options = copyObject(options);

      if (options.persistent === undefined) options.persistent = true;
      if (options.recursive === undefined) options.recursive = false;
      if (options.throwIfNoEntry === undefined) options.throwIfNoEntry = true;

      let watcher;
      const watchers = require('internal/fs/watchers');
      const path = getValidatedPath(filename);

      if (options.recursive && !isMacOS && !isWindows) {
        const nonNativeWatcher = require('internal/fs/recursive_watch');
        watcher = new nonNativeWatcher.FSWatcher(options);
        watcher[watchers.kFSWatchStart](path);
      } else {
        watcher = new watchers.FSWatcher();
        watcher[watchers.kFSWatchStart](path,
                                        options.persistent,
                                        options.recursive,
                                        options.encoding,
                                        options.ignore,
                                        options.throwIfNoEntry);
      }

      if (listener) {
        watcher.addListener('change', listener);
      }
      if (options.signal) {
        if (options.signal.aborted) {
          process.nextTick(() => watcher.close());
        } else {
          const listener = () => watcher.close();
          kResistStopPropagation ??= require('internal/event_target').kResistStopPropagation;
          options.signal.addEventListener('abort', listener, { __proto__: null, [kResistStopPropagation]: true });
          watcher.once('close', () => {
            options.signal.removeEventListener('abort', listener);
          });
        }
      }

      return watcher;
    }

    const statWatchers = new SafeMap();

    function watchFile(filename, options, listener) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.watchFile(filename, options, listener);
        if (result !== undefined) return result;
      }
      filename = getValidatedPath(filename);
      filename = pathModule.resolve(filename);
      let stat;

      if (options === null || typeof options !== 'object') {
        listener = options;
        options = null;
      }

      options = {

        interval: 5007,
        persistent: true,
        ...options,
      };

      validateFunction(listener, 'listener');

      stat = statWatchers.get(filename);
      const watchers = require('internal/fs/watchers');
      if (stat === undefined) {
        stat = new watchers.StatWatcher(options.bigint);
        stat[watchers.kFSStatWatcherStart](filename,
                                           options.persistent, options.interval);
        statWatchers.set(filename, stat);
      } else {
        stat[watchers.kFSStatWatcherAddOrCleanRef]('add');
      }

      stat.addListener('change', listener);
      return stat;
    }

    function unwatchFile(filename, listener) {
      const h = vfsState.handlers;
      if (h !== null) {
        if (h.unwatchFile(filename, listener)) return;
      }
      filename = getValidatedPath(filename);
      filename = pathModule.resolve(filename);
      const stat = statWatchers.get(filename);

      if (stat === undefined) return;
      const watchers = require('internal/fs/watchers');
      if (typeof listener === 'function') {
        const beforeListenerCount = stat.listenerCount('change');
        stat.removeListener('change', listener);
        if (stat.listenerCount('change') < beforeListenerCount)
          stat[watchers.kFSStatWatcherAddOrCleanRef]('clean');
      } else {
        stat.removeAllListeners('change');
        stat[watchers.kFSStatWatcherAddOrCleanRef]('cleanAll');
      }

      if (stat.listenerCount('change') === 0) {
        stat.stop();
        statWatchers.delete(filename);
      }
    }

    let splitRoot;
    let getRealpathRootLstatPath;
    if (isWindows) {

      const splitRootRe = /^(?:[a-zA-Z]:|[\\/]{2}[^\\/]+[\\/][^\\/]+)?[\\/]*/;
      const namespacedDriveRootRe = /^\\\\\?\\([a-zA-Z]:\\)$/;
      splitRoot = function splitRoot(str) {
        return SideEffectFreeRegExpPrototypeExec(splitRootRe, str)[0];
      };

      getRealpathRootLstatPath = function getRealpathRootLstatPath(path) {
        const match = SideEffectFreeRegExpPrototypeExec(namespacedDriveRootRe, path);
        return match === null ? path : match[1];
      };
    } else {
      splitRoot = function splitRoot(str) {
        for (let i = 0; i < str.length; ++i) {
          if (StringPrototypeCharCodeAt(str, i) !== CHAR_FORWARD_SLASH)
            return StringPrototypeSlice(str, 0, i);
        }
        return str;
      };

    }

    function encodeRealpathResult(result, options) {
      if (!options || !options.encoding || options.encoding === 'utf8')
        return result;
      const asBuffer = Buffer.from(result);
      if (options.encoding === 'buffer') {
        return asBuffer;
      }
      return asBuffer.toString(options.encoding);
    }

    let nextPart;
    if (isWindows) {
      nextPart = function nextPart(p, i) {
        for (; i < p.length; ++i) {
          const ch = StringPrototypeCharCodeAt(p, i);

          if (ch === CHAR_BACKWARD_SLASH || ch === CHAR_FORWARD_SLASH)
            return i;
        }
        return -1;
      };
    } else {
      nextPart = function nextPart(p, i) {
        return StringPrototypeIndexOf(p, '/', i);
      };
    }

    function realpathSync(p, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.realpathSync(p, options);
        if (result !== undefined) return result;
      }
      options = getOptions(options);
      p = toPathIfFileURL(p);
      if (typeof p !== 'string') {
        p += '';
      }
      validatePath(p);
      p = pathModule.resolve(p);

      const cache = options[realpathCacheKey];
      const maybeCachedResult = cache?.get(p);
      if (maybeCachedResult) {
        return maybeCachedResult;
      }

      const seenLinks = new SafeMap();
      const knownHard = new SafeSet();
      const original = p;

      let reachedPipeOrSocket = false;

      let pos;

      let current;

      let base;

      let previous;

      current = base = splitRoot(p);
      pos = current.length;

      if (isWindows) {
        const out = binding.lstat(
          getRealpathRootLstatPath(base), false, undefined, true );
        if (out === undefined) {
          return;
        }
        knownHard.add(base);
      }

      while (pos < p.length) {

        const result = nextPart(p, pos);
        previous = current;
        if (result === -1) {
          const last = StringPrototypeSlice(p, pos);
          current += last;
          base = previous + last;
          pos = p.length;
        } else {
          current += StringPrototypeSlice(p, pos, result + 1);
          base = previous + StringPrototypeSlice(p, pos, result);
          pos = result + 1;
        }

        if (knownHard.has(base) || cache?.get(base) === base) {
          if (reachedPipeOrSocket) {
            break;
          }
          continue;
        }

        let resolvedLink;
        const maybeCachedResolved = cache?.get(base);
        if (maybeCachedResolved) {
          resolvedLink = maybeCachedResolved;
        } else {

          const stats = binding.lstat(base, true, undefined, true );
          if (stats === undefined) {
            return;
          }

          if (!isFileType(stats, S_IFLNK)) {
            knownHard.add(base);
            cache?.set(base, base);
            continue;
          }

          let linkTarget = null;
          let id;
          if (!isWindows) {
            const dev = BigIntPrototypeToString(stats[0], 32);
            const ino = BigIntPrototypeToString(stats[7], 32);
            id = `${dev}:${ino}`;
            if (seenLinks.has(id)) {
              linkTarget = seenLinks.get(id);
            }
          }
          if (linkTarget === null) {
            const targetStats = binding.stat(base, false, undefined, true);
            reachedPipeOrSocket = isFileType(targetStats, S_IFIFO) ||
              isFileType(targetStats, S_IFSOCK);
            linkTarget = binding.readlink(base, undefined);
          }
          resolvedLink = pathModule.resolve(previous, linkTarget);

          cache?.set(base, resolvedLink);
          if (!isWindows) seenLinks.set(id, linkTarget);
        }

        p = pathModule.resolve(resolvedLink, StringPrototypeSlice(p, pos));

        current = base = splitRoot(p);
        pos = current.length;

        if (isWindows && !knownHard.has(base)) {
          const out = binding.lstat(
            getRealpathRootLstatPath(base), false, undefined, true );
          if (out === undefined) {
            return;
          }
          knownHard.add(base);
        }
      }

      cache?.set(original, p);
      return encodeRealpathResult(p, options);
    }

    realpathSync.native = (path, options) => {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.realpathSync(path, options);
        if (result !== undefined) return result;
      }
      options = getOptions(options);
      return binding.realpath(
        getValidatedPath(path),
        options.encoding,
      );
    };

    function realpath(p, options, callback) {
      if (typeof options === 'function') {
        callback = options;
        options = undefined;
      } else {
        validateFunction(callback, 'cb');
      }

      const h = vfsState.handlers;
      if (h !== null && vfsResult(h.realpath(p, options), callback)) return;

      options = getOptions(options);
      p = toPathIfFileURL(p);

      if (typeof p !== 'string') {
        p += '';
      }
      validatePath(p);
      p = pathModule.resolve(p);

      const seenLinks = new SafeMap();
      const knownHard = new SafeSet();

      let reachedPipeOrSocket = false;

      let pos;

      let current;

      let base;

      let previous;

      current = base = splitRoot(p);
      pos = current.length;

      if (isWindows && !knownHard.has(base)) {
        fs.lstat(getRealpathRootLstatPath(base), (err) => {
          if (err) return callback(err);
          knownHard.add(base);
          LOOP();
        });
      } else {
        process.nextTick(LOOP);
      }

      function LOOP() {

        if (pos >= p.length) {
          return callback(null, encodeRealpathResult(p, options));
        }

        const result = nextPart(p, pos);
        previous = current;
        if (result === -1) {
          const last = StringPrototypeSlice(p, pos);
          current += last;
          base = previous + last;
          pos = p.length;
        } else {
          current += StringPrototypeSlice(p, pos, result + 1);
          base = previous + StringPrototypeSlice(p, pos, result);
          pos = result + 1;
        }

        if (knownHard.has(base)) {
          if (reachedPipeOrSocket) {
            return callback(null, encodeRealpathResult(p, options));
          }
          return process.nextTick(LOOP);
        }

        return fs.lstat(base, { bigint: true }, gotStat);
      }

      function gotStat(err, stats) {
        if (err) return callback(err);

        if (!stats.isSymbolicLink()) {
          knownHard.add(base);
          return process.nextTick(LOOP);
        }

        let id;
        if (!isWindows) {
          const dev = BigIntPrototypeToString(stats.dev, 32);
          const ino = BigIntPrototypeToString(stats.ino, 32);
          id = `${dev}:${ino}`;
          if (seenLinks.has(id)) {
            return gotTarget(null, seenLinks.get(id));
          }
        }
        fs.stat(base, (err, targetStats) => {
          if (err) return callback(err);

          reachedPipeOrSocket = targetStats.isFIFO() || targetStats.isSocket();

          fs.readlink(base, (err, target) => {
            if (!isWindows) seenLinks.set(id, target);
            gotTarget(err, target);
          });
        });
      }

      function gotTarget(err, target) {
        if (err) return callback(err);

        gotResolvedLink(pathModule.resolve(previous, target));
      }

      function gotResolvedLink(resolvedLink) {

        p = pathModule.resolve(resolvedLink, StringPrototypeSlice(p, pos));
        current = base = splitRoot(p);
        pos = current.length;

        if (isWindows && !knownHard.has(base)) {
          fs.lstat(getRealpathRootLstatPath(base), (err) => {
            if (err) return callback(err);
            knownHard.add(base);
            LOOP();
          });
        } else {
          process.nextTick(LOOP);
        }
      }
    }

    realpath.native = (path, options, callback) => {
      callback = makeCallback(callback || options);
      const h = vfsState.handlers;
      if (h !== null && vfsResult(h.realpath(path, options), callback)) return;
      options = getOptions(options);
      path = getValidatedPath(path);
      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.realpath(path, options.encoding, req);
    };

    function mkdtemp(prefix, options, callback) {
      callback = makeCallback(typeof options === 'function' ? options : callback);

      const h = vfsState.handlers;
      if (h !== null && vfsResult(h.mkdtemp(prefix, typeof options === 'function' ? undefined : options), callback)) return;

      options = getOptions(options);

      prefix = getValidatedPath(prefix, 'prefix');
      warnOnNonPortableTemplate(prefix);

      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.mkdtemp(prefix, options.encoding, req);
    }

    function mkdtempSync(prefix, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.mkdtempSync(prefix, options);
        if (result !== undefined) return result;
      }

      options = getOptions(options);

      prefix = getValidatedPath(prefix, 'prefix');
      warnOnNonPortableTemplate(prefix);
      return binding.mkdtemp(prefix, options.encoding);
    }

    function mkdtempDisposableSync(prefix, options) {
      options = getOptions(options);

      prefix = getValidatedPath(prefix, 'prefix');
      warnOnNonPortableTemplate(prefix);

      const path = binding.mkdtemp(prefix, options.encoding);

      const fullPath = pathModule.resolve(process.cwd(), path);

      const remove = () => {
        binding.rmSync(fullPath, 0 , true , 100 );
      };
      return {
        path,
        remove,
        [SymbolDispose]() {
          remove();
        },
      };
    }

    function copyFile(src, dest, mode, callback) {
      if (typeof mode === 'function') {
        callback = mode;
        mode = 0;
      }

      const h = vfsState.handlers;
      if (h !== null && vfsVoid(h.copyFile(src, dest, mode), callback)) return;

      src = getValidatedPath(src, 'src');
      dest = getValidatedPath(dest, 'dest');
      callback = makeCallback(callback);

      const req = new FSReqCallback();
      req.oncomplete = callback;
      binding.copyFile(src, dest, mode, req);
    }

    function copyFileSync(src, dest, mode) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.copyFileSync(src, dest, mode);
        if (result !== undefined) return;
      }
      binding.copyFile(
        getValidatedPath(src, 'src'),
        getValidatedPath(dest, 'dest'),
        mode,
      );
    }

    function cp(src, dest, options, callback) {
      if (typeof options === 'function') {
        callback = options;
        options = undefined;
      }
      callback = makeCallback(callback);
      options = validateCpOptions(options);
      src = getValidatedPath(src, 'src');
      dest = getValidatedPath(dest, 'dest');
      lazyLoadCp();
      cpFn(src, dest, options, callback);
    }

    function cpSync(src, dest, options) {
      options = validateCpOptions(options);
      src = getValidatedPath(src, 'src');
      dest = getValidatedPath(dest, 'dest');
      lazyLoadCp();
      cpSyncFn(src, dest, options);
    }

    function lazyLoadStreams() {
      if (!ReadStream) {
        ({ ReadStream, WriteStream } = require('internal/fs/streams'));
        FileReadStream = ReadStream;
        FileWriteStream = WriteStream;
      }
    }

    function createReadStream(path, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.createReadStream(path, options);
        if (result !== undefined) return result;
      }
      lazyLoadStreams();
      return new ReadStream(path, options);
    }

    function createWriteStream(path, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.createWriteStream(path, options);
        if (result !== undefined) return result;
      }
      lazyLoadStreams();
      return new WriteStream(path, options);
    }

    const lazyGlob = getLazy(() => require('internal/fs/glob').Glob);

    function glob(pattern, options, callback) {
      if (typeof options === 'function') {
        callback = options;
        options = undefined;
      }
      callback = makeCallback(callback);

      const Glob = lazyGlob();
      PromisePrototypeThen(
        ArrayFromAsync(new Glob(pattern, options).glob()),
        (res) => callback(null, res),
        callback,
      );
    }

    function globSync(pattern, options) {
      const Glob = lazyGlob();
      return new Glob(pattern, options).globSync();
    }

    module.exports = fs = {
      appendFile,
      appendFileSync,
      access,
      accessSync,
      chown,
      chownSync,
      chmod,
      chmodSync,
      close,
      closeSync,
      copyFile,
      copyFileSync,
      cp,
      cpSync,
      createReadStream,
      createWriteStream,
      exists,
      existsSync,
      fchown,
      fchownSync,
      fchmod,
      fchmodSync,
      fdatasync,
      fdatasyncSync,
      fstat,
      fstatSync,
      fsync,
      fsyncSync,
      ftruncate,
      ftruncateSync,
      futimes,
      futimesSync,
      glob,
      globSync,
      lchown,
      lchownSync,
      lchmod: constants.O_SYMLINK !== undefined ? lchmod : undefined,
      lchmodSync: constants.O_SYMLINK !== undefined ? lchmodSync : undefined,
      link,
      linkSync,
      lstat,
      lstatSync,
      lutimes,
      lutimesSync,
      mkdir,
      mkdirSync,
      mkdtemp,
      mkdtempSync,
      mkdtempDisposableSync,
      open,
      openSync,
      openAsBlob,
      openAsBlobSync,
      readdir,
      readdirSync,
      read,
      readSync,
      readv,
      readvSync,
      readFile,
      readFileSync,
      readlink,
      readlinkSync,
      realpath,
      realpathSync,
      rename,
      renameSync,
      rm,
      rmSync,
      rmdir,
      rmdirSync,
      stat,
      statfs,
      statSync,
      statfsSync,
      symlink,
      symlinkSync,
      truncate,
      truncateSync,
      unwatchFile,
      unlink,
      unlinkSync,
      utimes,
      utimesSync,
      watch,
      watchFile,
      writeFile,
      writeFileSync,
      write,
      writeSync,
      writev,
      writevSync,
      Dirent,
      Stats,

      get ReadStream() {
        lazyLoadStreams();
        return ReadStream;
      },

      set ReadStream(val) {
        ReadStream = val;
      },

      get WriteStream() {
        lazyLoadStreams();
        return WriteStream;
      },

      set WriteStream(val) {
        WriteStream = val;
      },

      get FileReadStream() {
        lazyLoadStreams();
        return FileReadStream;
      },

      set FileReadStream(val) {
        FileReadStream = val;
      },

      get FileWriteStream() {
        lazyLoadStreams();
        return FileWriteStream;
      },

      set FileWriteStream(val) {
        FileWriteStream = val;
      },

      get Utf8Stream() {
        lazyLoadUtf8Stream();
        return Utf8Stream;
      },

      _toUnixTimestamp: toUnixTimestamp,
    };

    defineLazyProperties(
      fs,
      'internal/fs/dir',
      ['Dir', 'opendir', 'opendirSync'],
    );

    ObjectDefineProperties(fs, {
      constants: {
        __proto__: null,
        configurable: false,
        enumerable: true,
        value: constants,
      },
      promises: {
        __proto__: null,
        configurable: true,
        enumerable: true,
        get() {
          promises ??= require('internal/fs/promises').exports;
          return promises;
        },
      },
    });
  },

  "internal/fs/utils": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      ArrayPrototypePush,
      BigInt,
      Date,
      DateNow,
      DatePrototypeGetTime,
      ErrorCaptureStackTrace,
      FunctionPrototypeCall,
      MathFloor,
      MathMin,
      MathRound,
      Number,
      NumberIsFinite,
      ObjectDefineProperties,
      ObjectIs,
      ObjectSetPrototypeOf,
      ReflectOwnKeys,
      RegExpPrototypeSymbolReplace,
      StringPrototypeEndsWith,
      StringPrototypeIncludes,
      Symbol,
      TypedArrayPrototypeAt,
      TypedArrayPrototypeIncludes,
      globalThis,
    } = primordials;

    const { Buffer } = require('buffer');
    const { isBuffer: BufferIsBuffer } = Buffer;
    const {
      UVException,
      codes: {
        ERR_FS_EISDIR,
        ERR_INCOMPATIBLE_OPTION_PAIR,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_NO_TEMPORAL,
        ERR_OUT_OF_RANGE,
      },
      hideStackFrames,
    } = require('internal/errors');
    const {
      isArrayBufferView,
      isBigInt64Array,
      isDate,
      isUint8Array,
    } = require('internal/util/types');
    const {
      deprecate,
      isWindows,
      kEmptyObject,
      once,
      setOwnProperty,
    } = require('internal/util');
    const { toPathIfFileURL } = require('internal/url');
    const {
      validateAbortSignal,
      validateBoolean,
      validateBuffer,
      validateFunction,
      validateInt32,
      validateInteger,
      validateObject,
      validateUint32,
    } = require('internal/validators');
    const pathModule = require('path');
    const binding = internalBinding('fs');
    const {
      CHAR_BACKWARD_SLASH,
      CHAR_FORWARD_SLASH,
    } = require('internal/constants');
    const kType = Symbol('type');
    const kStats = Symbol('stats');
    const kPartialAtimeNs = Symbol('partialAtimeNs');
    const kPartialMtimeNs = Symbol('partialMtimeNs');
    const kPartialCtimeNs = Symbol('partialCtimeNs');
    const kPartialBirthtimeNs = Symbol('kPartialBirthtimeNs');
    const assert = require('internal/assert');

    const {
      fs: {
        F_OK = 0,
        W_OK = 0,
        R_OK = 0,
        X_OK = 0,
        COPYFILE_EXCL,
        COPYFILE_FICLONE,
        COPYFILE_FICLONE_FORCE,
        O_APPEND,
        O_CREAT,
        O_EXCL,
        O_RDONLY,
        O_RDWR,
        O_SYNC,
        O_TRUNC,
        O_WRONLY,
        S_IFBLK,
        S_IFCHR,
        S_IFDIR,
        S_IFIFO,
        S_IFLNK,
        S_IFMT,
        S_IFREG,
        S_IFSOCK,
        UV_FS_SYMLINK_DIR,
        UV_FS_SYMLINK_JUNCTION,
        UV_DIRENT_UNKNOWN,
        UV_DIRENT_FILE,
        UV_DIRENT_DIR,
        UV_DIRENT_LINK,
        UV_DIRENT_FIFO,
        UV_DIRENT_SOCKET,
        UV_DIRENT_CHAR,
        UV_DIRENT_BLOCK,
      },
      os: {
        errno: {
          EISDIR,
        },
      },
    } = internalBinding('constants');

    const kMinimumAccessMode = MathMin(F_OK, W_OK, R_OK, X_OK);
    const kMaximumAccessMode = F_OK | W_OK | R_OK | X_OK;

    const kDefaultCopyMode = 0;

    const kMinimumCopyMode = MathMin(
      kDefaultCopyMode,
      COPYFILE_EXCL,
      COPYFILE_FICLONE,
      COPYFILE_FICLONE_FORCE,
    );
    const kMaximumCopyMode = COPYFILE_EXCL |
                             COPYFILE_FICLONE |
                             COPYFILE_FICLONE_FORCE;

    const kIoMaxLength = 2 ** 31 - 1;

    const kReadFileUnknownBufferLength = 64 * 1024;
    const kReadFileBufferLength = 512 * 1024;

    const kWriteFileMaxChunkSize = 512 * 1024;

    const kMaxUserId = 2 ** 32 - 1;

    let fs;
    function lazyLoadFs() {
      return fs ??= require('fs');
    }

    function assertEncoding(encoding) {
      if (encoding && !Buffer.isEncoding(encoding)) {
        const reason = 'is invalid encoding';
        throw new ERR_INVALID_ARG_VALUE('encoding', encoding, reason);
      }
    }

    class Dirent {
      constructor(name, type, path) {
        this.name = name;
        this.parentPath = path;
        this[kType] = type;
      }

      isDirectory() {
        return this[kType] === UV_DIRENT_DIR;
      }

      isFile() {
        return this[kType] === UV_DIRENT_FILE;
      }

      isBlockDevice() {
        return this[kType] === UV_DIRENT_BLOCK;
      }

      isCharacterDevice() {
        return this[kType] === UV_DIRENT_CHAR;
      }

      isSymbolicLink() {
        return this[kType] === UV_DIRENT_LINK;
      }

      isFIFO() {
        return this[kType] === UV_DIRENT_FIFO;
      }

      isSocket() {
        return this[kType] === UV_DIRENT_SOCKET;
      }
    }

    class DirentFromStats extends Dirent {
      constructor(name, stats, path) {
        super(name, null, path);
        this[kStats] = stats;
      }
    }

    for (const name of ReflectOwnKeys(Dirent.prototype)) {
      if (name === 'constructor') {
        continue;
      }
      DirentFromStats.prototype[name] = function() {
        return this[kStats][name]();
      };
    }

    function copyObject(source) {
      const target = {};
      for (const key in source)
        target[key] = source[key];
      return target;
    }

    const bufferSep = Buffer.from(pathModule.sep);

    function join(path, name) {
      if ((typeof path === 'string' || isUint8Array(path)) &&
          name === undefined) {
        return path;
      }

      if (typeof path === 'string' && isUint8Array(name)) {
        const pathBuffer = Buffer.from(pathModule.join(path, pathModule.sep));
        return Buffer.concat([pathBuffer, name]);
      }

      if (typeof path === 'string' && typeof name === 'string') {
        return pathModule.join(path, name);
      }

      if (isUint8Array(path) && isUint8Array(name)) {
        return Buffer.concat([path, bufferSep, name]);
      }

      throw new ERR_INVALID_ARG_TYPE(
        'path', ['string', 'Buffer'], path);
    }

    function getDirents(path, { 0: names, 1: types }, callback) {
      let i;
      if (typeof callback === 'function') {
        const len = names.length;
        let toFinish = 0;
        callback = once(callback);
        for (i = 0; i < len; i++) {
          const type = types[i];
          if (type === UV_DIRENT_UNKNOWN) {
            const name = names[i];
            const idx = i;
            toFinish++;
            let filepath;
            try {
              filepath = join(path, name);
            } catch (err) {
              callback(err);
              return;
            }
            lazyLoadFs().lstat(filepath, (err, stats) => {
              if (err) {
                callback(err);
                return;
              }
              names[idx] = new DirentFromStats(name, stats, path);
              if (--toFinish === 0) {
                callback(null, names);
              }
            });
          } else {
            names[i] = new Dirent(names[i], types[i], path);
          }
        }
        if (toFinish === 0) {
          callback(null, names);
        }
      } else {
        const len = names.length;
        for (i = 0; i < len; i++) {
          names[i] = getDirent(path, names[i], types[i]);
        }
        return names;
      }
    }

    function getDirent(path, name, type, callback) {
      if (typeof callback === 'function') {
        if (type === UV_DIRENT_UNKNOWN) {
          let filepath;
          try {
            filepath = join(path, name);
          } catch (err) {
            callback(err);
            return;
          }
          lazyLoadFs().lstat(filepath, (err, stats) => {
            if (err) {
              callback(err);
              return;
            }
            callback(null, new DirentFromStats(name, stats, path));
          });
        } else {
          callback(null, new Dirent(name, type, path));
        }
      } else if (type === UV_DIRENT_UNKNOWN) {
        const filepath = join(path, name);
        const stats = lazyLoadFs().lstatSync(filepath);
        return new DirentFromStats(name, stats, path);
      } else {
        return new Dirent(name, type, path);
      }
    }

    function getRecursiveDirents(basePath, { 0: names, 1: types, 2: counts, 3: dirs }) {
      let i = 0;
      for (let d = 0; d < dirs.length; d++) {

        const parentPath = d === 0 ? basePath : joinParentPath(basePath, dirs[d]);
        for (const end = i + counts[d]; i < end; i++) {
          names[i] = new Dirent(names[i], types[i], parentPath);
        }
      }
      return names;
    }

    function joinParentPath(basePath, relative) {
      if (typeof basePath === 'string' && typeof relative === 'string') {
        return pathModule.join(basePath, relative);
      }
      const base = typeof basePath === 'string' ? Buffer.from(basePath) : basePath;
      const parts = [base];
      const last = base.length === 0 ? -1 : base[base.length - 1];
      if (last !== CHAR_FORWARD_SLASH && (!isWindows || last !== CHAR_BACKWARD_SLASH)) {
        ArrayPrototypePush(parts, Buffer.from(pathModule.sep));
      }
      ArrayPrototypePush(parts, typeof relative === 'string' ? Buffer.from(relative) : relative);
      return Buffer.concat(parts);
    }

    function collectRecursiveReaddirResult(dir, prefix, { 0: names, 1: types }, context) {
      const { length } = names;
      for (let i = 0; i < length; i++) {
        const name = names[i];
        const relative = prefix === '' ? name : `${prefix}${pathModule.sep}${name}`;
        let isDirectory;
        if (context.withFileTypes) {
          const dirent = getDirent(dir, name, types[i]);
          ArrayPrototypePush(context.results, dirent);

          isDirectory = dirent.isDirectory() ||
            (dirent.isSymbolicLink() && binding.internalModuleStat(pathModule.join(dir, name)) === 1);
        } else {
          ArrayPrototypePush(context.results, relative);
          const type = types[i];
          isDirectory = type === UV_DIRENT_DIR ||
            ((type === UV_DIRENT_LINK || type === UV_DIRENT_UNKNOWN) &&
             binding.internalModuleStat(pathModule.join(dir, name)) === 1);
        }
        if (isDirectory) {
          ArrayPrototypePush(context.dirs, pathModule.join(dir, name));
          ArrayPrototypePush(context.prefixes, relative);
        }
      }
    }

    function getOptions(options, defaultOptions = kEmptyObject) {
      if (options == null || typeof options === 'function') {
        return defaultOptions;
      }

      if (typeof options === 'string') {
        defaultOptions = { ...defaultOptions };
        defaultOptions.encoding = options;
        options = defaultOptions;
      } else if (typeof options !== 'object') {
        throw new ERR_INVALID_ARG_TYPE('options', ['string', 'Object'], options);
      }

      if (options.encoding !== 'buffer')
        assertEncoding(options.encoding);

      if (options.signal !== undefined) {
        validateAbortSignal(options.signal, 'options.signal');
      }

      return options;
    }

    function handleErrorFromBinding(ctx) {
      if (ctx.errno !== undefined) {
        const err = new UVException(ctx);
        ErrorCaptureStackTrace(err, handleErrorFromBinding);
        throw err;
      }
      if (ctx.error !== undefined) {

        ErrorCaptureStackTrace(ctx.error, handleErrorFromBinding);
        throw ctx.error;
      }
    }

    function preprocessSymlinkDestination(path, type, linkPath) {
      if (!isWindows) {

        return path;
      }
      path = '' + path;
      if (type === 'junction') {

        path = pathModule.resolve(linkPath, '..', path);
        return pathModule.toNamespacedPath(path);
      }
      if (pathModule.isAbsolute(path)) {

        return pathModule.toNamespacedPath(path);
      }

      return RegExpPrototypeSymbolReplace(/\//g, path, '\\');
    }

    function StatsBase(dev, mode, nlink, uid, gid, rdev, blksize,
                       ino, size, blocks) {
      this.dev = dev;
      this.mode = mode;
      this.nlink = nlink;
      this.uid = uid;
      this.gid = gid;
      this.rdev = rdev;
      this.blksize = blksize;
      this.ino = ino;
      this.size = size;
      this.blocks = blocks;
    }

    StatsBase.prototype.isDirectory = function() {
      return this._checkModeProperty(S_IFDIR);
    };

    StatsBase.prototype.isFile = function() {
      return this._checkModeProperty(S_IFREG);
    };

    StatsBase.prototype.isBlockDevice = function() {
      return this._checkModeProperty(S_IFBLK);
    };

    StatsBase.prototype.isCharacterDevice = function() {
      return this._checkModeProperty(S_IFCHR);
    };

    StatsBase.prototype.isSymbolicLink = function() {
      return this._checkModeProperty(S_IFLNK);
    };

    StatsBase.prototype.isFIFO = function() {
      return this._checkModeProperty(S_IFIFO);
    };

    StatsBase.prototype.isSocket = function() {
      return this._checkModeProperty(S_IFSOCK);
    };

    const kNsPerMsBigInt = 1_000_000n;
    const kNsPerSecBigInt = 1_000_000_000n;
    const kMsPerSec = 1_000;
    const kNsPerMs = 1_000_000;
    function msFromTimeSpec(sec, nsec) {
      return sec * kMsPerSec + nsec / kNsPerMs;
    }

    function nsFromTimeSpecBigInt(sec, nsec) {
      return sec * kNsPerSecBigInt + nsec;
    }

    let TemporalInstant;

    function instantFromNs(nsec) {
      TemporalInstant ??= globalThis.Temporal?.Instant;
      if (TemporalInstant === undefined) {
        throw new ERR_NO_TEMPORAL();
      }
      return new TemporalInstant(nsec);
    }

    function instantFromTimeSpecMs(msec, nsec) {
      TemporalInstant ??= globalThis.Temporal?.Instant;
      if (TemporalInstant === undefined) {
        throw new ERR_NO_TEMPORAL();
      }
      return new TemporalInstant(BigInt(MathFloor(msec / kMsPerSec)) * kNsPerSecBigInt + BigInt(nsec));
    }

    function dateFromMs(ms) {

      return new Date(MathRound(Number(ms)));
    }

    const lazyDateFields = {
      __proto__: null,
      atime: {
        __proto__: null,
        enumerable: true,
        configurable: true,
        get() {
          return setOwnProperty(this, 'atime', dateFromMs(this.atimeMs));
        },
        set(value) {
          setOwnProperty(this, 'atime', value);
        },
      },
      mtime: {
        __proto__: null,
        enumerable: true,
        configurable: true,
        get() {
          return setOwnProperty(this, 'mtime', dateFromMs(this.mtimeMs));
        },
        set(value) {
          setOwnProperty(this, 'mtime', value);
        },
      },
      ctime: {
        __proto__: null,
        enumerable: true,
        configurable: true,
        get() {
          return setOwnProperty(this, 'ctime', dateFromMs(this.ctimeMs));
        },
        set(value) {
          setOwnProperty(this, 'ctime', value);
        },
      },
      birthtime: {
        __proto__: null,
        enumerable: true,
        configurable: true,
        get() {
          return setOwnProperty(this, 'birthtime', dateFromMs(this.birthtimeMs));
        },
        set(value) {
          setOwnProperty(this, 'birthtime', value);
        },
      },
    };

    const lazyTemporalFields = {
      __proto__: null,
      atimeInstant: {
        __proto__: null,
        enumerable: true,
        configurable: true,
        get() {
          return setOwnProperty(this, 'atimeInstant',
                                instantFromTimeSpecMs(this.atimeMs, this[kPartialAtimeNs]));
        },
        set(value) {
          setOwnProperty(this, 'atimeInstant', value);
        },
      },
      mtimeInstant: {
        __proto__: null,
        enumerable: true,
        configurable: true,
        get() {
          return setOwnProperty(this, 'mtimeInstant',
                                instantFromTimeSpecMs(this.mtimeMs, this[kPartialMtimeNs]));
        },
        set(value) {
          setOwnProperty(this, 'mtimeInstant', value);
        },
      },
      ctimeInstant: {
        __proto__: null,
        enumerable: true,
        configurable: true,
        get() {
          return setOwnProperty(this, 'ctimeInstant',
                                instantFromTimeSpecMs(this.ctimeMs, this[kPartialCtimeNs]));
        },
        set(value) {
          setOwnProperty(this, 'ctimeInstant', value);
        },
      },
      birthtimeInstant: {
        __proto__: null,
        enumerable: true,
        configurable: true,
        get() {
          return setOwnProperty(this, 'birthtimeInstant',
                                instantFromTimeSpecMs(this.birthtimeMs, this[kPartialBirthtimeNs]));
        },
        set(value) {
          setOwnProperty(this, 'birthtimeInstant', value);
        },
      },
    };

    const lazyTemporalBigIntFields = {
      __proto__: null,
      atimeInstant: {
        __proto__: null,
        enumerable: true,
        configurable: true,
        get() {
          return setOwnProperty(this, 'atimeInstant', instantFromNs(this.atimeNs));
        },
        set(value) {
          setOwnProperty(this, 'atimeInstant', value);
        },
      },
      mtimeInstant: {
        __proto__: null,
        enumerable: true,
        configurable: true,
        get() {
          return setOwnProperty(this, 'mtimeInstant', instantFromNs(this.mtimeNs));
        },
        set(value) {
          setOwnProperty(this, 'mtimeInstant', value);
        },
      },
      ctimeInstant: {
        __proto__: null,
        enumerable: true,
        configurable: true,
        get() {
          return setOwnProperty(this, 'ctimeInstant', instantFromNs(this.ctimeNs));
        },
        set(value) {
          setOwnProperty(this, 'ctimeInstant', value);
        },
      },
      birthtimeInstant: {
        __proto__: null,
        enumerable: true,
        configurable: true,
        get() {
          return setOwnProperty(this, 'birthtimeInstant', instantFromNs(this.birthtimeNs));
        },
        set(value) {
          setOwnProperty(this, 'birthtimeInstant', value);
        },
      },
    };

    function BigIntStats(dev, mode, nlink, uid, gid, rdev, blksize,
                         ino, size, blocks,
                         atimeNs, mtimeNs, ctimeNs, birthtimeNs) {
      FunctionPrototypeCall(StatsBase, this, dev, mode, nlink, uid, gid, rdev, blksize, ino, size, blocks);

      this.atimeMs = atimeNs / kNsPerMsBigInt;
      this.mtimeMs = mtimeNs / kNsPerMsBigInt;
      this.ctimeMs = ctimeNs / kNsPerMsBigInt;
      this.birthtimeMs = birthtimeNs / kNsPerMsBigInt;
      this.atimeNs = atimeNs;
      this.mtimeNs = mtimeNs;
      this.ctimeNs = ctimeNs;
      this.birthtimeNs = birthtimeNs;
    }

    ObjectSetPrototypeOf(BigIntStats.prototype, StatsBase.prototype);
    ObjectSetPrototypeOf(BigIntStats, StatsBase);
    ObjectDefineProperties(BigIntStats.prototype, lazyDateFields);
    ObjectDefineProperties(BigIntStats.prototype, lazyTemporalBigIntFields);

    BigIntStats.prototype._checkModeProperty = function(property) {
      if (isWindows && (property === S_IFIFO || property === S_IFBLK ||
        property === S_IFSOCK)) {
        return false;
      }
      return (this.mode & BigInt(S_IFMT)) === BigInt(property);
    };

    function Stats(dev, mode, nlink, uid, gid, rdev, blksize,
                   ino, size, blocks,
                   atimeS, atimeNs, mtimeS, mtimeNs, ctimeS, ctimeNs, birthtimeS, birthtimeNs) {
      FunctionPrototypeCall(StatsBase, this, dev, mode, nlink, uid, gid, rdev,
                            blksize, ino, size, blocks);
      this.atimeMs = msFromTimeSpec(atimeS, atimeNs);
      this.mtimeMs = msFromTimeSpec(mtimeS, mtimeNs);
      this.ctimeMs = msFromTimeSpec(ctimeS, ctimeNs);
      this.birthtimeMs = msFromTimeSpec(birthtimeS, birthtimeNs);
      this[kPartialAtimeNs] = atimeNs;
      this[kPartialMtimeNs] = mtimeNs;
      this[kPartialCtimeNs] = ctimeNs;
      this[kPartialBirthtimeNs] = birthtimeNs;
    }

    ObjectSetPrototypeOf(Stats.prototype, StatsBase.prototype);
    ObjectSetPrototypeOf(Stats, StatsBase);
    ObjectDefineProperties(Stats.prototype, lazyDateFields);
    ObjectDefineProperties(Stats.prototype, lazyTemporalFields);

    Stats.prototype._checkModeProperty = function(property) {
      if (isWindows && (property === S_IFIFO || property === S_IFBLK ||
        property === S_IFSOCK)) {
        return false;
      }
      return (this.mode & S_IFMT) === property;
    };

    function getStatsFromBinding(stats, offset = 0) {
      if (isBigInt64Array(stats)) {
        return new BigIntStats(
          stats[0 + offset], stats[1 + offset], stats[2 + offset],
          stats[3 + offset], stats[4 + offset], stats[5 + offset],
          stats[6 + offset], stats[7 + offset], stats[8 + offset],
          stats[9 + offset],
          nsFromTimeSpecBigInt(stats[10 + offset], stats[11 + offset]),
          nsFromTimeSpecBigInt(stats[12 + offset], stats[13 + offset]),
          nsFromTimeSpecBigInt(stats[14 + offset], stats[15 + offset]),
          nsFromTimeSpecBigInt(stats[16 + offset], stats[17 + offset]),
        );
      }
      return new Stats(
        stats[0 + offset], stats[1 + offset], stats[2 + offset],
        stats[3 + offset], stats[4 + offset], stats[5 + offset],
        stats[6 + offset], stats[7 + offset], stats[8 + offset],
        stats[9 + offset],
        stats[10 + offset], stats[11 + offset],
        stats[12 + offset], stats[13 + offset],
        stats[14 + offset], stats[15 + offset],
        stats[16 + offset], stats[17 + offset],
      );
    }

    class StatFs {
      constructor(type, bsize, frsize, blocks, bfree, bavail, files, ffree) {
        this.type = type;
        this.bsize = bsize;
        this.frsize = frsize;
        this.blocks = blocks;
        this.bfree = bfree;
        this.bavail = bavail;
        this.files = files;
        this.ffree = ffree;
      }
    }

    function getStatFsFromBinding(stats) {
      return new StatFs(
        stats[0], stats[1], stats[2], stats[3], stats[4], stats[5], stats[6], stats[7],
      );
    }

    function stringToFlags(flags, name = 'flags') {
      if (typeof flags === 'number') {
        validateInt32(flags, name);

        return flags + 0;
      }

      if (flags == null) {
        return O_RDONLY;
      }

      switch (flags) {
        case 'r' : return O_RDONLY;
        case 'rs' :
        case 'sr' : return O_RDONLY | O_SYNC;
        case 'r+' : return O_RDWR;
        case 'rs+' :
        case 'sr+' : return O_RDWR | O_SYNC;

        case 'w' : return O_TRUNC | O_CREAT | O_WRONLY;
        case 'wx' :
        case 'xw' : return O_TRUNC | O_CREAT | O_WRONLY | O_EXCL;

        case 'w+' : return O_TRUNC | O_CREAT | O_RDWR;
        case 'wx+':
        case 'xw+': return O_TRUNC | O_CREAT | O_RDWR | O_EXCL;

        case 'a' : return O_APPEND | O_CREAT | O_WRONLY;
        case 'ax' :
        case 'xa' : return O_APPEND | O_CREAT | O_WRONLY | O_EXCL;
        case 'as' :
        case 'sa' : return O_APPEND | O_CREAT | O_WRONLY | O_SYNC;

        case 'a+' : return O_APPEND | O_CREAT | O_RDWR;
        case 'ax+':
        case 'xa+': return O_APPEND | O_CREAT | O_RDWR | O_EXCL;
        case 'as+':
        case 'sa+': return O_APPEND | O_CREAT | O_RDWR | O_SYNC;
      }

      throw new ERR_INVALID_ARG_VALUE('flags', flags);
    }

    const stringToSymlinkType = hideStackFrames((type) => {
      switch (type) {
        case undefined:
        case null:
        case 'file':
          return 0;
        case 'dir':
          return UV_FS_SYMLINK_DIR;
        case 'junction':
          return UV_FS_SYMLINK_JUNCTION;
      }
    });

    function toUnixTimestamp(time, name = 'time') {

      if (typeof time === 'string' && +time == time) {
        return +time;
      }
      if (NumberIsFinite(time)) {
        if (time < 0) {
          return DateNow() / 1000;
        }
        return time;
      }
      if (isDate(time)) {

        return DatePrototypeGetTime(time) / 1000;
      }
      throw new ERR_INVALID_ARG_TYPE(name, ['Date', 'Time in seconds'], time);
    }

    const validateOffsetLengthRead = hideStackFrames(
      (offset, length, bufferLength) => {
        if (offset < 0) {
          throw new ERR_OUT_OF_RANGE.HideStackFramesError('offset', '>= 0', offset);
        }
        if (length < 0) {
          throw new ERR_OUT_OF_RANGE.HideStackFramesError('length', '>= 0', length);
        }
        if (offset + length > bufferLength) {
          throw new ERR_OUT_OF_RANGE.HideStackFramesError('length',
                                                          `<= ${bufferLength - offset}`, length);
        }
      },
    );

    const validateOffsetLengthWrite = hideStackFrames(
      (offset, length, byteLength) => {
        if (offset > byteLength) {
          throw new ERR_OUT_OF_RANGE.HideStackFramesError('offset', `<= ${byteLength}`, offset);
        }

        if (length > byteLength - offset) {
          throw new ERR_OUT_OF_RANGE.HideStackFramesError('length', `<= ${byteLength - offset}`, length);
        }

        if (length < 0) {
          throw new ERR_OUT_OF_RANGE.HideStackFramesError('length', '>= 0', length);
        }

        validateInt32.withoutStackTrace(length, 'length', 0);
      },
    );

    const validatePath = hideStackFrames((path, propName = 'path') => {
      if (typeof path !== 'string' && !isUint8Array(path)) {
        throw new ERR_INVALID_ARG_TYPE.HideStackFramesError(propName, ['string', 'Buffer', 'URL'], path);
      }

      const pathIsString = typeof path === 'string';
      const pathIsUint8Array = isUint8Array(path);

      if ((!pathIsString && !pathIsUint8Array) ||
          (pathIsString && !StringPrototypeIncludes(path, '\u0000')) ||
          (pathIsUint8Array && !TypedArrayPrototypeIncludes(path, 0))) {
        return;
      }

      throw new ERR_INVALID_ARG_VALUE.HideStackFramesError(
        propName,
        path,
        'must be a string, Uint8Array, or URL without null bytes',
      );
    });

    const getValidatedPath = hideStackFrames((fileURLOrPath, propName = 'path') => {
      const path = toPathIfFileURL(fileURLOrPath);
      validatePath(path, propName);
      return path;
    });

    const getValidatedFd = hideStackFrames((fd, propName = 'fd') => {
      if (ObjectIs(fd, -0)) {
        return 0;
      }

      validateInt32(fd, propName, 0);

      return fd;
    });

    const validateBufferArray = hideStackFrames((buffers, propName = 'buffers') => {
      if (!ArrayIsArray(buffers))
        throw new ERR_INVALID_ARG_TYPE.HideStackFramesError(propName, 'ArrayBufferView[]', buffers);

      for (let i = 0; i < buffers.length; i++) {
        if (!isArrayBufferView(buffers[i]))
          throw new ERR_INVALID_ARG_TYPE.HideStackFramesError(propName, 'ArrayBufferView[]', buffers);
      }

      return buffers;
    });

    let nonPortableTemplateWarn = true;

    function warnOnNonPortableTemplate(template) {

      if (nonPortableTemplateWarn &&
        ((typeof template === 'string' && StringPrototypeEndsWith(template, 'X')) ||
        (typeof template !== 'string' && TypedArrayPrototypeAt(template, -1) === 0x58))) {
        process.emitWarning('mkdtemp() templates ending with X are not portable. ' +
                            'For details see: https://nodejs.org/api/fs.html');
        nonPortableTemplateWarn = false;
      }
    }

    const defaultCpOptions = {
      dereference: false,
      errorOnExist: false,
      filter: undefined,
      force: true,
      preserveTimestamps: false,
      recursive: false,
      verbatimSymlinks: false,
    };

    const defaultRmOptions = {
      recursive: false,
      force: false,
      retryDelay: 100,
      maxRetries: 0,
    };

    const validateCpOptions = hideStackFrames((options) => {
      if (options === undefined)
        return { ...defaultCpOptions };
      validateObject(options, 'options');
      options = { ...defaultCpOptions, ...options };
      validateBoolean(options.dereference, 'options.dereference');
      validateBoolean(options.errorOnExist, 'options.errorOnExist');
      validateBoolean(options.force, 'options.force');
      validateBoolean(options.preserveTimestamps, 'options.preserveTimestamps');
      validateBoolean(options.recursive, 'options.recursive');
      validateBoolean(options.verbatimSymlinks, 'options.verbatimSymlinks');
      options.mode = getValidMode(options.mode, 'copyFile');
      if (options.dereference === true && options.verbatimSymlinks === true) {
        throw new ERR_INCOMPATIBLE_OPTION_PAIR.HideStackFramesError('dereference', 'verbatimSymlinks');
      }
      if (options.filter !== undefined) {
        validateFunction(options.filter, 'options.filter');
      }
      return options;
    });

    const validateRmOptions = hideStackFrames((path, options, expectDir, cb) => {
      options = validateRmdirOptions(options, defaultRmOptions);
      validateBoolean.withoutStackTrace(options.force, 'options.force');
      validateBoolean.withoutStackTrace(options.recursive, 'options.recursive');
      validateInt32.withoutStackTrace(options.retryDelay, 'options.retryDelay', 0);
      validateUint32.withoutStackTrace(options.maxRetries, 'options.maxRetries');

      lazyLoadFs().lstat(path, (err, stats) => {
        if (err) {
          if (options.force && err.code === 'ENOENT') {
            return cb(null, options);
          }
          return cb(err, options);
        }

        if (expectDir && !stats.isDirectory()) {
          return cb(false);
        }

        if (stats.isDirectory() && !options.recursive) {
          const err = new ERR_FS_EISDIR.HideStackFramesError({
            code: 'EISDIR',
            message: 'is a directory',
            path,
            syscall: 'rm',
            errno: EISDIR,
          });

          return cb(err);
        }
        return cb(null, options);
      });
    });

    const validateRmOptionsSync = hideStackFrames((path, options, expectDir) => {
      options = validateRmdirOptions.withoutStackTrace(options, defaultRmOptions);
      validateBoolean.withoutStackTrace(options.force, 'options.force');
      validateBoolean.withoutStackTrace(options.recursive, 'options.recursive');
      validateInt32.withoutStackTrace(options.retryDelay, 'options.retryDelay', 0);
      validateUint32.withoutStackTrace(options.maxRetries, 'options.maxRetries');

      if (!options.force || expectDir || !options.recursive) {
        const isDirectory = lazyLoadFs()
          .lstatSync(path, { throwIfNoEntry: !options.force })?.isDirectory();

        if (expectDir && !isDirectory) {
          return false;
        }

        if (isDirectory && !options.recursive) {
          throw new ERR_FS_EISDIR.HideStackFramesError({
            code: 'EISDIR',
            message: 'is a directory',
            path,
            syscall: 'rm',
            errno: EISDIR,
          });
        }
      }

      return options;
    });

    const validateRmdirOptions = hideStackFrames(
      (options, defaults = { __proto__: null }) => {
        if (options === undefined)
          return defaults;
        validateObject.withoutStackTrace(options, 'options');

        options = { ...defaults, ...options };

        return options;
      });

    const getValidMode = hideStackFrames((mode, type) => {
      let min = kMinimumAccessMode;
      let max = kMaximumAccessMode;
      let def = F_OK;
      if (type === 'copyFile') {
        min = kMinimumCopyMode;
        max = kMaximumCopyMode;
        def = mode || kDefaultCopyMode;
      } else {
        assert(type === 'access');
      }
      if (mode == null) {
        return def;
      }
      validateInteger.withoutStackTrace(mode, 'mode', min, max);
      return mode;
    });

    const validateStringAfterArrayBufferView = hideStackFrames((buffer, name) => {
      if (typeof buffer !== 'string') {
        throw new ERR_INVALID_ARG_TYPE.HideStackFramesError(
          name,
          ['string', 'Buffer', 'TypedArray', 'DataView'],
          buffer,
        );
      }
    });

    const validateReadFileBufferOptions = hideStackFrames((options) => {
      const { buffer } = options;

      if (buffer !== undefined && typeof buffer !== 'function' &&
          !isArrayBufferView(buffer)) {
        throw new ERR_INVALID_ARG_TYPE.HideStackFramesError(
          'options.buffer',
          ['Buffer', 'TypedArray', 'DataView', 'Function'],
          buffer,
        );
      }
    });

    function getReadFileBufferByteLengthName(options) {
      return typeof options.buffer === 'function' ?
        'options.buffer().byteLength' :
        'options.buffer.byteLength';
    }

    const getReadFileBuffer = hideStackFrames((options, size) => {
      let { buffer } = options;

      if (typeof buffer === 'function') {
        buffer = options.buffer(size);
        validateBuffer.withoutStackTrace(buffer, 'options.buffer()');
      }

      if (buffer === undefined) {
        return undefined;
      }

      if (!BufferIsBuffer(buffer)) {
        buffer = Buffer.from(buffer.buffer, buffer.byteOffset, buffer.byteLength);
      }

      if (size > buffer.byteLength) {
        throw new ERR_INVALID_ARG_VALUE.HideStackFramesError(
          getReadFileBufferByteLengthName(options),
          buffer.byteLength,
          `is smaller than the file size of ${size} bytes`,
        );
      }

      return buffer;
    });

    const createReadFileBufferTooSmallError = hideStackFrames((name, byteLength) => {
      return new ERR_INVALID_ARG_VALUE.HideStackFramesError(
        name,
        byteLength,
        'is too small to contain the entire file',
      );
    });

    const validatePosition = hideStackFrames((position, name, length) => {
      if (typeof position === 'number') {
        validateInteger.withoutStackTrace(position, name, -1);
      } else if (typeof position === 'bigint') {
        const maxPosition = 2n ** 63n - 1n - BigInt(length);
        if (!(position >= -1n && position <= maxPosition)) {
          throw new ERR_OUT_OF_RANGE.HideStackFramesError(name,
                                                          `>= -1 && <= ${maxPosition}`,
                                                          position);
        }
      } else {
        throw new ERR_INVALID_ARG_TYPE.HideStackFramesError(name, ['integer', 'bigint'], position);
      }
    });

    const vfsState = { __proto__: null, handlers: null };
    function setVfsHandlers(handlers) { vfsState.handlers = handlers; }

    module.exports = {
      collectRecursiveReaddirResult,
      constants: {
        kIoMaxLength,
        kMaxUserId,
        kReadFileBufferLength,
        kReadFileUnknownBufferLength,
        kWriteFileMaxChunkSize,
      },
      assertEncoding,
      setVfsHandlers,
      vfsState,
      BigIntStats,
      copyObject,
      Dirent,
      DirentFromStats,
      getDirent,
      getDirents,
      getOptions,
      getRecursiveDirents,
      getValidatedFd,
      getValidatedPath,
      handleErrorFromBinding,
      preprocessSymlinkDestination,
      realpathCacheKey: Symbol('realpathCacheKey'),
      getStatFsFromBinding,
      getStatsFromBinding,
      stringToFlags,
      stringToSymlinkType,
      Stats: deprecate(Stats, 'fs.Stats constructor is deprecated.', 'DEP0180'),
      toUnixTimestamp,
      validateBufferArray,
      validateCpOptions,
      validateOffsetLengthRead,
      validateOffsetLengthWrite,
      validatePath,
      validatePosition,
      validateReadFileBufferOptions,
      getReadFileBuffer,
      getReadFileBufferByteLengthName,
      createReadFileBufferTooSmallError,
      validateRmOptions,
      validateRmOptionsSync,
      validateRmdirOptions,
      validateStringAfterArrayBufferView,
      warnOnNonPortableTemplate,
    };
  },

  "internal/fs/promises": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      Error,
      ErrorCaptureStackTrace,
      FunctionPrototypeBind,
      MathMax,
      MathMin,
      Promise,
      PromisePrototypeThen,
      PromiseReject,
      PromiseResolve,
      PromiseWithResolvers,
      SafeArrayIterator,
      SafePromisePrototypeFinally,
      SafePromiseRace,
      SafeSet,
      Symbol,
      SymbolAsyncDispose,
      SymbolAsyncIterator,
      SymbolDispose,
      SymbolIterator,
      Uint8Array,
      uncurryThis,
    } = primordials;

    const { fs: constants } = internalBinding('constants');
    const {
      F_OK,
      O_SYMLINK,
      O_WRONLY,
      S_IFMT,
      S_IFREG,
    } = constants;

    const binding = internalBinding('fs');
    const { Buffer } = require('buffer');
    const { isBuffer: BufferIsBuffer } = Buffer;
    const BufferToString = uncurryThis(Buffer.prototype.toString);

    const {
      AbortError,
      aggregateTwoErrors,
      codes: {
        ERR_ACCESS_DENIED,
        ERR_FS_FILE_TOO_LARGE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_STATE,
        ERR_METHOD_NOT_IMPLEMENTED,
        ERR_OPERATION_FAILED,
        ERR_OUT_OF_RANGE,
      },
    } = require('internal/errors');
    const { isArrayBufferView } = require('internal/util/types');

    const {
      constants: {
        kIoMaxLength,
        kMaxUserId,
        kReadFileBufferLength,
        kReadFileUnknownBufferLength,
        kWriteFileMaxChunkSize,
      },
      collectRecursiveReaddirResult,
      copyObject,
      getDirents,
      getRecursiveDirents,
      getOptions,
      getStatFsFromBinding,
      getStatsFromBinding,
      getValidatedPath,
      getReadFileBuffer,
      getReadFileBufferByteLengthName,
      preprocessSymlinkDestination,
      stringToFlags,
      stringToSymlinkType,
      toUnixTimestamp,
      handleErrorFromBinding: handleSyncErrorFromBinding,
      validateBufferArray,
      validateCpOptions,
      validateOffsetLengthRead,
      validateOffsetLengthWrite,
      validatePosition,
      validateReadFileBufferOptions,
      validateRmOptions,
      validateRmdirOptions,
      validateStringAfterArrayBufferView,
      vfsState,
      warnOnNonPortableTemplate,
    } = require('internal/fs/utils');
    const { opendir } = require('internal/fs/dir');
    const {
      parseFileMode,
      validateAbortSignal,
      validateBoolean,
      validateBuffer,
      validateEncoding,
      validateInteger,
      validateObject,
      validateOneOf,
      kValidateObjectAllowNullable,
    } = require('internal/validators');
    const pathModule = require('path');
    const {
      getLazy,
      kEmptyObject,
      lazyDOMException,
      promisify,
      isWindows,
      isMacOS,
    } = require('internal/util');
    const { getOptionValue } = require('internal/options');
    const EventEmitter = require('events');
    const { StringDecoder } = require('string_decoder');
    const { kFSWatchStart, watch } = require('internal/fs/watchers');
    const nonNativeWatcher = require('internal/fs/recursive_watch');
    const { isIterable } = require('internal/streams/utils');
    const assert = require('internal/assert');

    const permission = require('internal/process/permission');

    const kHandle = Symbol('kHandle');
    const kFd = Symbol('kFd');
    const kRefs = Symbol('kRefs');
    const kClosePromise = Symbol('kClosePromise');
    const kCloseReason = Symbol('kCloseReason');
    const kCloseResolve = Symbol('kCloseResolve');
    const kCloseReject = Symbol('kCloseReject');
    const kRef = Symbol('kRef');
    const kUnref = Symbol('kUnref');
    const kLocked = Symbol('kLocked');
    const kCloseSync = Symbol('kCloseSync');

    const { kUsePromises } = binding;
    const {
      kDeserialize, kTransfer, kTransferList, markTransferMode,
    } = require('internal/worker/js_transferable');

    const getDirectoryEntriesPromise = promisify(getDirents);
    const validateRmOptionsPromise = promisify(validateRmOptions);

    let cpPromises;
    function lazyLoadCpPromises() {
      return cpPromises ??= require('internal/fs/cp/cp').cpFn;
    }

    let fsStreams;
    function lazyFsStreams() {
      return fsStreams ??= require('internal/fs/streams');
    }

    const lazyRimRaf = getLazy(() => require('internal/fs/rimraf').rimrafPromises);

    const lazyReadableStream = getLazy(() =>
      require('internal/webstreams/readablestream').ReadableStream,
    );

    let newStreamsPull;
    let newStreamsPullSync;
    let newStreamsParsePullArgs;
    let newStreamsToWriterUint8Array;
    let newStreamsConvertChunks;
    let newStreamsGetWriterSignal;
    function lazyNewStreams() {
      if (newStreamsPull === undefined) {
        const pullModule = require('internal/streams/iter/pull');
        newStreamsPull = pullModule.pull;
        newStreamsPullSync = pullModule.pullSync;
        const utils = require('internal/streams/iter/utils');
        newStreamsParsePullArgs = utils.parsePullArgs;
        newStreamsToWriterUint8Array = utils.toWriterUint8Array;
        newStreamsConvertChunks = utils.convertChunks;
        newStreamsGetWriterSignal = utils.getWriterSignal;
      }
    }

    function handleErrorFromBinding(error) {
      ErrorCaptureStackTrace(error, handleErrorFromBinding);
      return PromiseReject(error);
    }

    class FileHandle extends EventEmitter {
      #brandCheck = undefined;

      static isFileHandle(value) {
        return (value != null && typeof value === 'object' && #brandCheck in value);
      }

      constructor(filehandle) {
        super();
        markTransferMode(this, false, true);
        this[kHandle] = filehandle;
        this[kFd] = filehandle ? filehandle.fd : -1;

        this[kRefs] = 1;
        this[kClosePromise] = null;
      }

      getAsyncId() {
        return this[kHandle].getAsyncId();
      }

      get fd() {
        return this[kFd];
      }

      appendFile(data, options) {
        return fsCall(writeFile, this, data, options);
      }

      chmod(mode) {
        return fsCall(fchmod, this, mode);
      }

      chown(uid, gid) {
        return fsCall(fchown, this, uid, gid);
      }

      datasync() {
        return fsCall(fdatasync, this);
      }

      sync() {
        return fsCall(fsync, this);
      }

      read(buffer, offset, length, position) {
        return fsCall(read, this, buffer, offset, length, position);
      }

      readv(buffers, position) {
        return fsCall(readv, this, buffers, position);
      }

      readFile(options) {
        return fsCall(readFile, this, options);
      }

      readLines(options = undefined) {
        return new (require('internal/readline/interface').Interface)({
          input: this.createReadStream(options),
          crlfDelay: Infinity,
        });
      }

      stat(options) {
        return fsCall(fstat, this, options);
      }

      truncate(len = 0) {
        return fsCall(ftruncate, this, len);
      }

      utimes(atime, mtime) {
        return fsCall(futimes, this, atime, mtime);
      }

      write(buffer, offset, length, position) {
        return fsCall(write, this, buffer, offset, length, position);
      }

      writev(buffers, position) {
        return fsCall(writev, this, buffers, position);
      }

      writeFile(data, options) {
        return fsCall(writeFile, this, data, options);
      }

      close = () => {
        if (this[kFd] === -1) {
          return PromiseResolve();
        }

        if (this[kClosePromise]) {
          return this[kClosePromise];
        }

        this[kRefs]--;
        if (this[kRefs] === 0) {
          this[kFd] = -1;
          this[kClosePromise] = SafePromisePrototypeFinally(
            this[kHandle].close(),
            () => { this[kClosePromise] = undefined; },
          );
        } else {
          this[kClosePromise] = SafePromisePrototypeFinally(
            new Promise((resolve, reject) => {
              this[kCloseResolve] = resolve;
              this[kCloseReject] = reject;
            }), () => {
              this[kClosePromise] = undefined;
              this[kCloseReject] = undefined;
              this[kCloseResolve] = undefined;
            },
          );
        }

        this.emit('close');
        return this[kClosePromise];
      };

      [kCloseSync]() {
        if (this[kFd] === -1) return;
        if (this[kClosePromise]) {
          throw new ERR_INVALID_STATE('The FileHandle is closing');
        }
        this[kFd] = -1;
        this[kHandle].closeSync();
        this.emit('close');
      }

      async [SymbolAsyncDispose]() {
        await this.close();
      }

      readableWebStream(options = kEmptyObject) {
        if (this[kFd] === -1)
          throw new ERR_INVALID_STATE('The FileHandle is closed');
        if (this[kClosePromise])
          throw new ERR_INVALID_STATE('The FileHandle is closing');
        if (this[kLocked])
          throw new ERR_INVALID_STATE('The FileHandle is locked');
        this[kLocked] = true;

        validateObject(options, 'options');
        const {
          type = 'bytes',
          autoClose = false,
        } = options;

        validateBoolean(autoClose, 'options.autoClose');

        if (type !== 'bytes') {
          process.emitWarning(
            'A non-"bytes" options.type has no effect. A byte-oriented steam is ' +
            'always created.',
            'ExperimentalWarning',
          );
        }

        const readFn = FunctionPrototypeBind(this.read, this);
        const ondone = async () => {
          this[kUnref]();
          if (autoClose) await this.close();
        };

        const ReadableStream = lazyReadableStream();
        const readable = new ReadableStream({
          type: 'bytes',
          autoAllocateChunkSize: 16384,

          async pull(controller) {
            const view = controller.byobRequest.view;
            const { bytesRead } = await readFn(view, 0, view.byteLength);

            if (bytesRead === 0) {
              controller.close();
              await ondone();
            }

            controller.byobRequest.respond(bytesRead);
          },

          async cancel() {
            await ondone();
          },
        });

        const {
          readableStreamCancel,
        } = require('internal/webstreams/readablestream');
        this[kRef]();
        this.once('close', () => {
          readableStreamCancel(readable);
        });

        return readable;
      }

      createReadStream(options = undefined) {
        const { ReadStream } = lazyFsStreams();
        return new ReadStream(undefined, { ...options, fd: this });
      }

      createWriteStream(options = undefined) {
        const { WriteStream } = lazyFsStreams();
        return new WriteStream(undefined, { ...options, fd: this });
      }

      [kTransfer]() {
        if (this[kClosePromise] || this[kRefs] > 1) {
          throw lazyDOMException('Cannot transfer FileHandle while in use',
                                 'DataCloneError');
        }

        const handle = this[kHandle];
        this[kFd] = -1;
        this[kCloseReason] = 'The FileHandle has been transferred';
        this[kHandle] = null;
        this[kRefs] = 0;

        return {
          data: { handle },
          deserializeInfo: 'internal/fs/promises:FileHandle',
        };
      }

      [kTransferList]() {
        return [ this[kHandle] ];
      }

      [kDeserialize]({ handle }) {
        this[kHandle] = handle;
        this[kFd] = handle.fd;
      }

      [kRef]() {
        this[kRefs]++;
      }

      [kUnref]() {
        this[kRefs]--;
        if (this[kRefs] === 0) {
          this[kFd] = -1;
          PromisePrototypeThen(
            this[kHandle].close(),
            this[kCloseResolve],
            this[kCloseReject],
          );
        }
      }
    }

    if (getOptionValue('--experimental-stream-iter')) {
      const kNullPrototo = { __proto__: null };
      const kDefaultChunkSize = 131072;
      const kNone = -1;

      FileHandle.prototype.pull = function pull(...args) {
        if (this[kFd] === kNone)
          throw new ERR_INVALID_STATE('The FileHandle is closed');
        if (this[kClosePromise])
          throw new ERR_INVALID_STATE('The FileHandle is closing');
        if (this[kLocked])
          throw new ERR_INVALID_STATE('The FileHandle is locked');

        lazyNewStreams();
        const { transforms, options = kNullPrototo } = newStreamsParsePullArgs(args);

        const {
          autoClose = false,
          chunkSize: readSize = kDefaultChunkSize,
          signal,
        } = options;
        let {
          start: pos = kNone,
          limit: remaining = kNone,
        } = options;

        const handle = this;
        const fd = this[kFd];

        validateBoolean(autoClose, 'options.autoClose');

        if (pos !== kNone) {
          validateInteger(pos, 'options.start', 0);
        }
        if (remaining !== kNone) {
          validateInteger(remaining, 'options.limit', 1);
        }
        if (readSize !== undefined) {
          validateInteger(readSize, 'options.chunkSize', 1);
        }
        if (signal !== undefined) {
          validateAbortSignal(signal, 'options.signal');
        }

        this[kLocked] = true;

        const source = {
          __proto__: null,
          async *[SymbolAsyncIterator]() {
            handle[kRef]();
            try {
              if (signal) {

                while (remaining !== 0) {
                  if (signal.aborted) {
                    throw signal.reason;
                  }
                  const toRead = remaining > 0 ?
                    MathMin(readSize, remaining) : readSize;
                  const buf = Buffer.allocUnsafe(toRead);
                  let bytesRead;
                  try {
                    bytesRead =
                      (await binding.read(fd, buf, 0,
                                          toRead, pos, kUsePromises)) || 0;
                  } catch (err) {
                    ErrorCaptureStackTrace(err, handleErrorFromBinding);
                    throw err;
                  }
                  if (bytesRead === 0) break;
                  if (pos >= 0) pos += bytesRead;
                  if (remaining > 0) remaining -= bytesRead;
                  yield [bytesRead < toRead ? buf.subarray(0, bytesRead) : buf];
                }
              } else {

                while (remaining !== 0) {
                  const toRead = remaining > 0 ?
                    MathMin(readSize, remaining) : readSize;
                  const buf = Buffer.allocUnsafe(toRead);
                  let bytesRead;
                  try {
                    bytesRead =
                      (await binding.read(fd, buf, 0,
                                          toRead, pos, kUsePromises)) || 0;
                  } catch (err) {
                    ErrorCaptureStackTrace(err, handleErrorFromBinding);
                    throw err;
                  }
                  if (bytesRead === 0) break;
                  if (pos >= 0) pos += bytesRead;
                  if (remaining > 0) remaining -= bytesRead;
                  yield [bytesRead < toRead ? buf.subarray(0, bytesRead) : buf];
                }
              }
            } finally {
              handle[kLocked] = false;
              handle[kUnref]();
              if (autoClose) {
                await handle.close();
              }
            }
          },
        };

        if (transforms.length > 0) {
          const pullArgs = [...transforms];
          if (options) {
            ArrayPrototypePush(pullArgs, options);
          }
          return newStreamsPull(source, ...pullArgs);
        }
        return source;
      };

      FileHandle.prototype.pullSync = function pullSync(...args) {
        if (this[kFd] === kNone)
          throw new ERR_INVALID_STATE('The FileHandle is closed');
        if (this[kClosePromise])
          throw new ERR_INVALID_STATE('The FileHandle is closing');
        if (this[kLocked])
          throw new ERR_INVALID_STATE('The FileHandle is locked');

        lazyNewStreams();
        const { transforms, options = kNullPrototo } = newStreamsParsePullArgs(args);

        const {
          autoClose = false,
          chunkSize: readSize = kDefaultChunkSize,
        } = options;
        let {
          start: pos = kNone,
          limit: remaining = kNone,
        } = options;

        const handle = this;
        const fd = this[kFd];

        validateBoolean(autoClose, 'options.autoClose');

        if (pos !== kNone) {
          validateInteger(pos, 'options.start', 0);
        }
        if (remaining !== kNone) {
          validateInteger(remaining, 'options.limit', 1);
        }
        if (readSize !== undefined) {
          validateInteger(readSize, 'options.chunkSize', 1);
        }

        this[kLocked] = true;

        handle[kRef]();

        function cleanup() {
          handle[kLocked] = false;
          handle[kUnref]();
          if (autoClose) {
            handle[kCloseSync]();
          }
        }

        const source = {
          __proto__: null,
          [SymbolIterator]() {
            let done = false;
            return {
              __proto__: null,
              next() {
                if (done || remaining === 0) {
                  if (!done) {
                    done = true;
                    cleanup();
                  }
                  return { done: true, value: undefined };
                }
                const toRead = remaining > 0 ?
                  MathMin(readSize, remaining) : readSize;
                const buf = Buffer.allocUnsafe(toRead);
                let bytesRead;
                try {
                  bytesRead = binding.read(fd, buf, 0, toRead, pos) || 0;
                } catch (err) {
                  done = true;
                  cleanup();
                  throw err;
                }
                if (bytesRead === 0) {
                  done = true;
                  cleanup();
                  return { done: true, value: undefined };
                }
                if (pos >= 0) pos += bytesRead;
                if (remaining > 0) remaining -= bytesRead;
                const chunk = bytesRead < toRead ?
                  buf.subarray(0, bytesRead) : buf;
                return { done: false, value: [chunk] };
              },
              return() {
                if (!done) {
                  done = true;
                  cleanup();
                }
                return { done: true, value: undefined };
              },
            };
          },
        };

        if (transforms.length > 0) {
          return newStreamsPullSync(source, ...transforms);
        }
        return source;
      };

      FileHandle.prototype.writer = function writer(options = kNullPrototo) {
        if (this[kFd] === kNone)
          throw new ERR_INVALID_STATE('The FileHandle is closed');
        if (this[kClosePromise])
          throw new ERR_INVALID_STATE('The FileHandle is closing');
        if (this[kLocked])
          throw new ERR_INVALID_STATE('The FileHandle is locked');

        lazyNewStreams();

        validateObject(options, 'options');
        const {
          autoClose = false,
          chunkSize: syncWriteThreshold = kDefaultChunkSize,
        } = options;
        let {
          start: pos = kNone,
          limit: bytesRemaining = kNone,
        } = options;

        const handle = this;
        const fd = this[kFd];
        let totalBytesWritten = 0;
        let closed = false;
        let closing = false;
        let pendingEnd = null;
        let endingCleanup = false;
        let errored = false;
        let error;
        let asyncPending = 0;
        let released = false;
        const pendingWrites = new SafeSet();

        validateBoolean(autoClose, 'options.autoClose');

        if (pos !== kNone) {
          validateInteger(pos, 'options.start', 0);
        }
        if (bytesRemaining !== kNone) {
          validateInteger(bytesRemaining, 'options.limit', 1);
        }
        if (syncWriteThreshold !== undefined) {
          validateInteger(syncWriteThreshold, 'options.chunkSize', 1);
        }

        this[kLocked] = true;
        handle[kRef]();

        async function writeAll(buf, offset, length, position, signal) {
          let retries = 0;
          while (length > 0) {
            const bytesWritten = (await PromisePrototypeThen(
              binding.writeBuffer(fd, buf, offset, length, position,
                                  kUsePromises),
              undefined,
              handleErrorFromBinding,
            )) || 0;

            signal?.throwIfAborted();

            if (bytesWritten === 0) {
              if (++retries > 5) {
                throw new ERR_OPERATION_FAILED('write failed after retries');
              }
            } else {
              retries = 0;
            }

            totalBytesWritten += bytesWritten;
            offset += bytesWritten;
            length -= bytesWritten;
            if (position >= 0) position += bytesWritten;
          }
        }

        async function writevAll(buffers, position, signal) {
          let totalSize = 0;
          for (let i = 0; i < buffers.length; i++) {
            totalSize += buffers[i].byteLength;
          }

          let retries = 0;
          while (totalSize > 0) {
            const bytesWritten = (await PromisePrototypeThen(
              binding.writeBuffers(fd, buffers, position, kUsePromises),
              undefined,
              handleErrorFromBinding,
            )) || 0;

            signal?.throwIfAborted();

            if (bytesWritten === 0) {
              if (++retries > 5) {
                throw new ERR_OPERATION_FAILED('writev failed after retries');
              }
            } else {
              retries = 0;
            }

            totalBytesWritten += bytesWritten;
            totalSize -= bytesWritten;
            if (position >= 0) position += bytesWritten;

            if (totalSize > 0) {

              const remaining = Buffer.concat(buffers);
              const wrote = bytesWritten;
              await writeAll(remaining, wrote, remaining.length - wrote,
                             position, signal);
              return;
            }
          }
        }

        function releaseAfterFailure() {
          if (!errored || asyncPending !== 0 || released) return;
          released = true;
          handle[kLocked] = false;
          handle[kUnref]();
          if (autoClose) {
            handle[kCloseSync]();
          }
        }

        function finishEnd() {
          if (!closing || errored || asyncPending !== 0 || endingCleanup) return;
          endingCleanup = true;
          PromisePrototypeThen(cleanup(), () => {
            endingCleanup = false;
            if (errored) return;
            closing = false;
            closed = true;
            pendingEnd.resolve(totalBytesWritten);
            pendingEnd = null;
          }, (error) => {
            endingCleanup = false;
            if (errored) return;
            closing = false;
            closed = true;
            pendingEnd.reject(error);
            pendingEnd = null;
          });
        }

        function trackOperation(operation) {
          const { promise, resolve, reject } = PromiseWithResolvers();
          const pending = { __proto__: null, reject };
          pendingWrites.add(pending);
          asyncPending++;
          PromisePrototypeThen(operation, (value) => {
            const active = pendingWrites.delete(pending);
            asyncPending--;
            releaseAfterFailure();
            if (active) resolve(value);
            finishEnd();
          }, (error) => {
            const active = pendingWrites.delete(pending);
            asyncPending--;
            releaseAfterFailure();
            if (active) reject(error);
            finishEnd();
          });
          return promise;
        }

        function writeSyncAll(buf, offset, length, position) {
          let retries = 0;
          while (length > 0) {
            const ctx = {};
            const bytesWritten = binding.writeBuffer(
              fd, buf, offset, length, position, undefined, ctx) || 0;
            if (ctx.errno !== undefined) {
              handleSyncErrorFromBinding(ctx);
            }
            if (bytesWritten === 0) {
              if (++retries > 5) {
                throw new ERR_OPERATION_FAILED('write failed after retries');
              }
            } else {
              retries = 0;
            }
            totalBytesWritten += bytesWritten;
            offset += bytesWritten;
            length -= bytesWritten;
            if (position >= 0) position += bytesWritten;
          }
        }

        async function cleanup() {
          if (released) return;
          released = true;
          handle[kLocked] = false;
          handle[kUnref]();
          if (autoClose) {
            await handle.close();
          }
        }

        return {
          __proto__: null,
          write(chunk, options = kNullPrototo) {
            chunk = newStreamsToWriterUint8Array(chunk);
            const signal = newStreamsGetWriterSignal(options);
            if (errored) {
              return PromiseReject(error);
            }
            if (closed) {
              return PromiseReject(
                new ERR_INVALID_STATE.TypeError('The writer is closed'));
            }
            if (closing) {
              return PromiseReject(
                new ERR_INVALID_STATE.TypeError('The writer is closing'));
            }
            if (signal?.aborted) {
              return PromiseReject(signal.reason);
            }
            if (bytesRemaining >= 0 && chunk.byteLength > bytesRemaining) {
              return PromiseReject(
                new ERR_OUT_OF_RANGE('write', `<= ${bytesRemaining} bytes`,
                                     chunk.byteLength));
            }
            if (bytesRemaining > 0) bytesRemaining -= chunk.byteLength;
            const position = pos;
            if (pos >= 0) pos += chunk.byteLength;
            return trackOperation(
              writeAll(chunk, 0, chunk.byteLength, position, signal));
          },

          writev(chunks, options = kNullPrototo) {
            chunks = newStreamsConvertChunks(chunks);
            const signal = newStreamsGetWriterSignal(options);
            if (errored) {
              return PromiseReject(error);
            }
            if (closed) {
              return PromiseReject(
                new ERR_INVALID_STATE.TypeError('The writer is closed'));
            }
            if (closing) {
              return PromiseReject(
                new ERR_INVALID_STATE.TypeError('The writer is closing'));
            }
            if (signal?.aborted) {
              return PromiseReject(signal.reason);
            }
            let totalSize = 0;
            for (let i = 0; i < chunks.length; i++) {
              totalSize += chunks[i].byteLength;
            }
            if (bytesRemaining >= 0 && totalSize > bytesRemaining) {
              return PromiseReject(
                new ERR_OUT_OF_RANGE('writev', `<= ${bytesRemaining} bytes`,
                                     totalSize));
            }
            if (bytesRemaining > 0) bytesRemaining -= totalSize;
            const position = pos;
            if (pos >= 0) pos += totalSize;
            return trackOperation(writevAll(chunks, position, signal));
          },

          writeSync(chunk) {
            chunk = newStreamsToWriterUint8Array(chunk);
            if (errored || closed || closing || asyncPending) return false;
            const length = chunk.byteLength;
            if (length > syncWriteThreshold) return false;
            if (length === 0) return true;
            if (bytesRemaining >= 0 && length > bytesRemaining) return false;
            const position = pos;

            const ctx = {};
            const bytesWritten = binding.writeBuffer(
              fd, chunk, 0, length, position, undefined, ctx) || 0;
            if (ctx.errno !== undefined) return false;
            totalBytesWritten += bytesWritten;
            if (position >= 0) {
              pos = position + bytesWritten;
            }
            if (bytesWritten === length) {
              if (bytesRemaining > 0) bytesRemaining -= length;
              return true;
            }

            writeSyncAll(chunk, bytesWritten, length - bytesWritten,
                         position >= 0 ? position + bytesWritten : -1);
            if (bytesRemaining > 0) bytesRemaining -= length;
            return true;
          },

          writevSync(chunks) {
            chunks = newStreamsConvertChunks(chunks);
            if (errored || closed || closing || asyncPending) return false;
            let totalSize = 0;
            for (let i = 0; i < chunks.length; i++) {
              totalSize += chunks[i].byteLength;
            }
            if (totalSize > syncWriteThreshold) return false;
            if (totalSize === 0) return true;
            if (bytesRemaining >= 0 && totalSize > bytesRemaining) return false;
            const position = pos;

            let bytesWritten;
            try {
              bytesWritten = binding.writeBuffers(fd, chunks, position) || 0;
            } catch {
              return false;
            }
            totalBytesWritten += bytesWritten;
            if (position >= 0) {
              pos = position + bytesWritten;
            }
            if (bytesWritten === totalSize) {
              if (bytesRemaining > 0) bytesRemaining -= totalSize;
              return true;
            }

            const rest = Buffer.concat(chunks);
            writeSyncAll(rest, bytesWritten,
                         rest.byteLength - bytesWritten,
                         position >= 0 ? position + bytesWritten : -1);
            if (bytesRemaining > 0) bytesRemaining -= totalSize;
            return true;
          },

          end(options = kNullPrototo) {
            const signal = newStreamsGetWriterSignal(options);
            if (errored) {
              return PromiseReject(error);
            }
            if (closed) {
              return PromiseResolve(totalBytesWritten);
            }
            if (closing) {
              return pendingEnd.promise;
            }
            if (signal?.aborted) {
              return PromiseReject(signal.reason);
            }
            closing = true;
            pendingEnd = PromiseWithResolvers();
            finishEnd();
            return pendingEnd.promise;
          },

          endSync() {
            if (errored) return -1;
            if (closed) return totalBytesWritten;
            if (closing) return -1;
            if (asyncPending) return -1;
            closed = true;
            released = true;
            handle[kLocked] = false;
            handle[kUnref]();
            if (autoClose) {
              handle[kCloseSync]();
            }
            return totalBytesWritten;
          },

          fail(reason) {
            if (closed || errored) return;
            errored = true;
            error = reason;
            closing = false;
            closed = true;
            pendingEnd?.reject(reason);
            pendingEnd = null;
            for (const pending of pendingWrites) {
              pending.reject(reason);
            }
            pendingWrites.clear();
            releaseAfterFailure();
          },

          [SymbolAsyncDispose]() {
            if (closing) {
              return pendingEnd?.promise ?? PromiseResolve();
            }
            if (!closed && !errored) {
              this.fail();
            }
            return PromiseResolve();
          },

          [SymbolDispose]() {
            this.fail();
          },
        };
      };
    }

    async function handleFdClose(fileOpPromise, closeFunc) {
      return PromisePrototypeThen(
        fileOpPromise,
        (result) => PromisePrototypeThen(closeFunc(), () => result),
        (opError) =>
          PromisePrototypeThen(
            closeFunc(),
            () => PromiseReject(opError),
            (closeError) => PromiseReject(aggregateTwoErrors(closeError, opError)),
          ),
      );
    }

    async function handleFdSync(fileOpPromise, handle) {
      return PromisePrototypeThen(
        fileOpPromise,
        (result) => PromisePrototypeThen(
          handle.sync(),
          () => result,
          (syncError) => PromiseReject(syncError),
        ),
        (opError) => PromiseReject(opError),
      );
    }

    async function fsCall(fn, handle, ...args) {
      assert(handle[kRefs] !== undefined,
             'handle must be an instance of FileHandle');

      if (handle.fd === -1) {

        const err = new Error(handle[kCloseReason] ?? 'file closed');
        err.code = 'EBADF';
        err.syscall = fn.name;
        throw err;
      }

      try {
        handle[kRef]();
        return await fn(handle, ...new SafeArrayIterator(args));
      } finally {
        handle[kUnref]();
      }
    }

    function checkAborted(signal) {
      if (signal?.aborted)
        throw new AbortError(undefined, { cause: signal.reason });
    }

    function rejectWithReason(signal, reject) {
      return () => {
        reject(new AbortError(undefined, { cause: signal.reason }));
      };
    }

    async function raceWithSignal(opPromise, signal) {
      if (!signal) return opPromise;
      const { promise: abortPromise, reject } = PromiseWithResolvers();

      using _ = EventEmitter.addAbortListener(signal,
                                              rejectWithReason(signal, reject));
      return await SafePromiseRace([opPromise, abortPromise]);
    }

    async function writeFileHandle(filehandle, data, signal, encoding) {
      checkAborted(signal);
      if (isCustomIterable(data)) {
        for await (const buf of data) {
          checkAborted(signal);
          const toWrite =
            isArrayBufferView(buf) ? buf : Buffer.from(buf, encoding || 'utf8');
          let remaining = toWrite.byteLength;
          while (remaining > 0) {
            const writeSize = MathMin(kWriteFileMaxChunkSize, remaining);
            const { bytesWritten } = await write(
              filehandle, toWrite, toWrite.byteLength - remaining, writeSize);
            remaining -= bytesWritten;
            checkAborted(signal);
          }
        }
        return;
      }
      data = new Uint8Array(data.buffer, data.byteOffset, data.byteLength);
      let remaining = data.byteLength;
      if (remaining === 0) return;
      do {
        checkAborted(signal);
        const { bytesWritten } =
          await write(filehandle, data, 0,
                      MathMin(kWriteFileMaxChunkSize, data.byteLength));
        remaining -= bytesWritten;
        data = new Uint8Array(
          data.buffer,
          data.byteOffset + bytesWritten,
          data.byteLength - bytesWritten,
        );
      } while (remaining > 0);
    }

    async function readFileHandleWithUserBuffer(filehandle, options, size) {
      const signal = options?.signal;
      const encoding = options?.encoding;
      const buffer = getReadFileBuffer(options, size);
      const byteLengthName = getReadFileBufferByteLengthName(options);
      let totalRead = 0;

      while (totalRead < buffer.byteLength) {
        checkAborted(signal);

        const length = size === 0 ?
          buffer.byteLength - totalRead :
          MathMin(size - totalRead, kReadFileBufferLength);

        const bytesRead = (await PromisePrototypeThen(
          binding.read(filehandle.fd, buffer, totalRead, length, -1, kUsePromises),
          undefined,
          handleErrorFromBinding,
        )) ?? 0;

        totalRead += bytesRead;

        if (bytesRead === 0 || totalRead === size) {
          const result = buffer.subarray(0, totalRead);
          return encoding ? result.toString(encoding) : result;
        }
      }

      if (size === 0) {
        checkAborted(signal);

        const extraBuffer = Buffer.allocUnsafeSlow(1);
        const bytesRead = (await PromisePrototypeThen(
          binding.read(filehandle.fd, extraBuffer, 0, 1, -1, kUsePromises),
          undefined,
          handleErrorFromBinding,
        )) ?? 0;

        if (bytesRead !== 0) {
          throw new ERR_INVALID_ARG_VALUE(
            byteLengthName,
            buffer.byteLength,
            'is too small to contain the entire file',
          );
        }
      }

      return encoding ? buffer.toString(encoding) : buffer.subarray(0, totalRead);
    }

    async function readFileHandle(filehandle, options, knownRegularFileSize) {
      const signal = options?.signal;
      const encoding = options?.encoding;
      const decoder = encoding && new StringDecoder(encoding);

      checkAborted(signal);

      let size = 0;
      let length = 0;
      if (knownRegularFileSize !== undefined) {

        size = knownRegularFileSize;
        length = encoding ? MathMin(size, kReadFileBufferLength) : size;
      } else {
        const statFields = await PromisePrototypeThen(
          binding.fstat(filehandle.fd, false, kUsePromises),
          undefined,
          handleErrorFromBinding,
        );

        checkAborted(signal);

        if ((statFields[1] & S_IFMT) === S_IFREG) {
          size = statFields[8];
          length = encoding ? MathMin(size, kReadFileBufferLength) : size;
        }
      }
      if (length === 0) {
        length = kReadFileUnknownBufferLength;
      }

      if (size > kIoMaxLength)
        throw new ERR_FS_FILE_TOO_LARGE(size);

      if (options.buffer !== undefined) {
        return readFileHandleWithUserBuffer(filehandle, options, size);
      }

      let totalRead = 0;
      const noSize = size === 0;
      let buffer = Buffer.allocUnsafeSlow(length);
      let result = '';
      let offset = 0;
      let buffers;
      const chunkedRead = length > kReadFileBufferLength;

      while (true) {
        checkAborted(signal);

        if (chunkedRead) {
          length = MathMin(size - totalRead, kReadFileBufferLength);
        }

        const bytesRead = (await PromisePrototypeThen(
          binding.read(filehandle.fd, buffer, offset, length, -1, kUsePromises),
          undefined,
          handleErrorFromBinding,
        )) ?? 0;
        totalRead += bytesRead;

        if (bytesRead === 0 ||
            totalRead === size ||
            (bytesRead !== buffer.length && !chunkedRead && !noSize)) {
          const singleRead = bytesRead === totalRead;

          const bytesToCheck = chunkedRead ? totalRead : bytesRead;

          if (bytesToCheck !== buffer.length) {
            buffer = buffer.subarray(0, bytesToCheck);
          }

          if (!encoding) {
            if (noSize && !singleRead) {
              ArrayPrototypePush(buffers, buffer);
              return Buffer.concat(buffers, totalRead);
            }
            return buffer;
          }

          if (singleRead) {
            return buffer.toString(encoding);
          }
          result += decoder.end(buffer);
          return result;
        }
        const readBuffer = bytesRead !== buffer.length ?
          buffer.subarray(0, bytesRead) :
          buffer;
        if (encoding) {
          result += decoder.write(readBuffer);
        } else if (size !== 0) {
          offset = totalRead;
        } else {
          buffers ??= [];

          ArrayPrototypePush(buffers, readBuffer);
          buffer = Buffer.allocUnsafeSlow(kReadFileUnknownBufferLength);
        }
      }
    }

    async function access(path, mode = F_OK) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.access(path, mode);
        if (promise !== undefined) { await promise; return; }
      }
      return await PromisePrototypeThen(
        binding.access(getValidatedPath(path), mode, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function cp(src, dest, options) {
      options = validateCpOptions(options);
      src = getValidatedPath(src, 'src');
      dest = getValidatedPath(dest, 'dest');
      return lazyLoadCpPromises()(src, dest, options);
    }

    async function copyFile(src, dest, mode) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.copyFile(src, dest, mode);
        if (promise !== undefined) { await promise; return; }
      }
      return await PromisePrototypeThen(
        binding.copyFile(
          getValidatedPath(src, 'src'),
          getValidatedPath(dest, 'dest'),
          mode,
          kUsePromises,
        ),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function open(path, flags, mode) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.promisesOpen(path, flags, mode);
        if (result !== undefined) return result;
      }
      path = getValidatedPath(path);
      const flagsNumber = stringToFlags(flags);
      mode = parseFileMode(mode, 'mode', 0o666);
      return new FileHandle(await PromisePrototypeThen(
        binding.openFileHandle(path, flagsNumber, mode, kUsePromises),
        undefined,
        handleErrorFromBinding,
      ));
    }

    async function read(handle, bufferOrParams, offset, length, position) {
      let buffer = bufferOrParams;
      if (!isArrayBufferView(buffer)) {

        if (bufferOrParams !== undefined) {
          validateObject(bufferOrParams, 'options', kValidateObjectAllowNullable);
        }
        ({
          buffer = Buffer.alloc(16384),
          offset = 0,
          length = buffer.byteLength - offset,
          position = null,
        } = bufferOrParams ?? kEmptyObject);

        validateBuffer(buffer);
      }

      if (offset !== null && typeof offset === 'object') {

        ({
          offset = 0,
          length = buffer.byteLength - offset,
          position = null,
        } = offset);
      }

      if (offset == null) {
        offset = 0;
      } else {
        validateInteger(offset, 'offset', 0);
      }

      length ??= buffer.byteLength - offset;
      length |= 0;

      if (position == null) {
        position = -1;
      } else {
        validatePosition(position, 'position', length);
      }

      if (length === 0)
        return { __proto__: null, bytesRead: length, buffer };

      if (buffer.byteLength === 0) {
        throw new ERR_INVALID_ARG_VALUE('buffer', buffer,
                                        'is empty and cannot be written');
      }

      validateOffsetLengthRead(offset, length, buffer.byteLength);

      const bytesRead = (await PromisePrototypeThen(
        binding.read(handle.fd, buffer, offset, length, position, kUsePromises),
        undefined,
        handleErrorFromBinding,
      )) || 0;

      return { __proto__: null, bytesRead, buffer };
    }

    async function readv(handle, buffers, position) {
      validateBufferArray(buffers);

      if (typeof position !== 'number')
        position = null;

      const bytesRead = (await PromisePrototypeThen(
        binding.readBuffers(handle.fd, buffers, position, kUsePromises),
        undefined,
        handleErrorFromBinding,
      )) || 0;
      return { __proto__: null, bytesRead, buffers };
    }

    async function write(handle, buffer, offsetOrOptions, length, position) {
      if (buffer?.byteLength === 0)
        return { __proto__: null, bytesWritten: 0, buffer };

      let offset = offsetOrOptions;
      if (isArrayBufferView(buffer)) {
        if (typeof offset === 'object') {
          ({
            offset = 0,
            length = buffer.byteLength - offset,
            position = null,
          } = offsetOrOptions ?? kEmptyObject);
        }

        if (offset == null) {
          offset = 0;
        } else {
          validateInteger(offset, 'offset', 0);
        }
        if (typeof length !== 'number')
          length = buffer.byteLength - offset;
        if (typeof position !== 'number')
          position = null;
        validateOffsetLengthWrite(offset, length, buffer.byteLength);
        const bytesWritten =
          (await PromisePrototypeThen(
            binding.writeBuffer(handle.fd, buffer, offset,
                                length, position, kUsePromises),
            undefined,
            handleErrorFromBinding,
          )) || 0;
        return { __proto__: null, bytesWritten, buffer };
      }

      validateStringAfterArrayBufferView(buffer, 'buffer');
      validateEncoding(buffer, length);
      const bytesWritten = (await PromisePrototypeThen(
        binding.writeString(handle.fd, buffer, offset, length, kUsePromises),
        undefined,
        handleErrorFromBinding,
      )) || 0;
      return { __proto__: null, bytesWritten, buffer };
    }

    async function writev(handle, buffers, position) {
      validateBufferArray(buffers);

      if (typeof position !== 'number')
        position = null;

      if (buffers.length === 0) {
        return { __proto__: null, bytesWritten: 0, buffers };
      }

      const bytesWritten = (await PromisePrototypeThen(
        binding.writeBuffers(handle.fd, buffers, position, kUsePromises),
        undefined,
        handleErrorFromBinding,
      )) || 0;
      return { __proto__: null, bytesWritten, buffers };
    }

    async function rename(oldPath, newPath) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.rename(oldPath, newPath);
        if (promise !== undefined) { await promise; return; }
      }
      oldPath = getValidatedPath(oldPath, 'oldPath');
      newPath = getValidatedPath(newPath, 'newPath');
      return await PromisePrototypeThen(
        binding.rename(oldPath, newPath, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function truncate(path, len = 0) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.truncate(path, len);
        if (promise !== undefined) { await promise; return; }
      }
      const fd = await open(path, 'r+');
      return handleFdClose(ftruncate(fd, len), fd.close);
    }

    async function ftruncate(handle, len = 0) {
      validateInteger(len, 'len');
      len = MathMax(0, len);
      return await PromisePrototypeThen(
        binding.ftruncate(handle.fd, len, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function rm(path, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.rm(path, options);
        if (promise !== undefined) { await promise; return; }
      }
      path = getValidatedPath(path);
      options = await validateRmOptionsPromise(path, options, false);
      return lazyRimRaf()(path, options);
    }

    async function rmdir(path, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.rmdir(path);
        if (promise !== undefined) { await promise; return; }
      }
      path = getValidatedPath(path);

      if (options?.recursive !== undefined) {
        throw new ERR_INVALID_ARG_VALUE(
          'options.recursive',
          options.recursive,
          'is no longer supported',
        );
      }

      options = validateRmdirOptions(options);

      return await PromisePrototypeThen(
        binding.rmdir(path, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function fdatasync(handle) {
      if (permission.isEnabled()) {
        throw new ERR_ACCESS_DENIED('fdatasync API is disabled when Permission Model is enabled.');
      }
      return await PromisePrototypeThen(
        binding.fdatasync(handle.fd, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function fsync(handle) {
      if (permission.isEnabled()) {
        throw new ERR_ACCESS_DENIED('fsync API is disabled when Permission Model is enabled.');
      }
      return await PromisePrototypeThen(
        binding.fsync(handle.fd, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function mkdir(path, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.mkdir(path, options);
        if (promise !== undefined) return (await promise).result;
      }
      if (typeof options === 'number' || typeof options === 'string') {
        options = { mode: options };
      }
      const {
        recursive = false,
        mode = 0o777,
      } = options || kEmptyObject;
      path = getValidatedPath(path);
      validateBoolean(recursive, 'options.recursive');

      return await PromisePrototypeThen(
        binding.mkdir(
          path,
          parseFileMode(mode, 'mode', 0o777),
          recursive,
          kUsePromises,
        ),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function readdirRecursive(originalPath, options) {
      if (permission.isEnabled()) {
        return readdirRecursiveWithPermissionModel(originalPath, options);
      }
      const withFileTypes = !!options.withFileTypes;
      const result = await PromisePrototypeThen(
        binding.readdirRecursive(
          originalPath,
          options.encoding,
          withFileTypes,
          kUsePromises,
        ),
        undefined,
        handleErrorFromBinding,
      );
      return withFileTypes ? getRecursiveDirents(originalPath, result) : result;
    }

    async function readdirRecursiveWithPermissionModel(basePath, options) {
      const { encoding } = options;
      const context = {
        withFileTypes: !!options.withFileTypes,
        results: [],
        dirs: [basePath],
        prefixes: [''],
      };
      for (let i = 0; i < context.dirs.length; i++) {
        const dir = context.dirs[i];
        const result = await PromisePrototypeThen(
          binding.readdir(dir, encoding, true, kUsePromises),
          undefined,
          handleErrorFromBinding,
        );
        collectRecursiveReaddirResult(dir, context.prefixes[i], result, context);
      }
      return context.results;
    }

    async function readdir(path, options) {
      options = getOptions(options);

      options = copyObject(options);

      path = getValidatedPath(path);

      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.readdir(path, options);
        if (promise !== undefined) return await promise;
      }
      if (options.recursive) {
        return readdirRecursive(path, options);
      }
      const result = await PromisePrototypeThen(
        binding.readdir(
          path,
          options.encoding,
          !!options.withFileTypes,
          kUsePromises,
        ),
        undefined,
        handleErrorFromBinding,
      );
      return options.withFileTypes ?
        getDirectoryEntriesPromise(path, result) :
        result;
    }

    async function readlink(path, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.readlink(path, options);
        if (promise !== undefined) return await promise;
      }
      options = getOptions(options);
      path = getValidatedPath(path, 'oldPath');
      return await PromisePrototypeThen(
        binding.readlink(path, options.encoding, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function symlink(target, path, type) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.symlink(target, path, type);
        if (promise !== undefined) { await promise; return; }
      }
      validateOneOf(type, 'type', ['dir', 'file', 'junction', null, undefined]);
      if (isWindows && type == null) {
        try {
          const absoluteTarget = pathModule.resolve(`${path}`, '..', `${target}`);
          type = (await stat(absoluteTarget)).isDirectory() ? 'dir' : 'file';
        } catch {

          type = 'file';
        }
      }

      if (permission.isEnabled() && !permission.has('fs') &&
          !permission.isAuditMode()) {
        throw new ERR_ACCESS_DENIED('fs.symlink API requires full fs.read and fs.write permissions.');
      }

      target = getValidatedPath(target, 'target');
      path = getValidatedPath(path);
      return await PromisePrototypeThen(
        binding.symlink(
          preprocessSymlinkDestination(target, type, path),
          path,
          stringToSymlinkType(type),
          kUsePromises,
        ),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function fstat(handle, options = { __proto__: null, bigint: false }) {
      validateObject(options, 'options');
      const { signal } = options;
      if (signal !== undefined) validateAbortSignal(signal, 'options.signal');
      checkAborted(signal);
      const result = await raceWithSignal(
        PromisePrototypeThen(
          binding.fstat(handle.fd, options.bigint, kUsePromises),
          undefined,
          handleErrorFromBinding,
        ),
        signal,
      );
      return getStatsFromBinding(result);
    }

    async function lstat(path, options = { __proto__: null, bigint: false }) {
      validateObject(options, 'options');
      const { signal } = options;
      if (signal !== undefined) validateAbortSignal(signal, 'options.signal');
      checkAborted(signal);
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.lstat(path, options);
        if (promise !== undefined) return await promise;
      }
      path = getValidatedPath(path);
      if (permission.isEnabled() && !permission.has('fs.read', path) &&
          !permission.isAuditMode()) {
        const resource = pathModule.toNamespacedPath(BufferIsBuffer(path) ? BufferToString(path) : path);
        throw new ERR_ACCESS_DENIED('Access to this API has been restricted', 'FileSystemRead', resource);
      }
      const result = await raceWithSignal(
        PromisePrototypeThen(
          binding.lstat(path, options.bigint, kUsePromises),
          undefined,
          handleErrorFromBinding,
        ),
        signal,
      );
      return getStatsFromBinding(result);
    }

    async function stat(path, options = { __proto__: null, bigint: false, throwIfNoEntry: true }) {
      validateObject(options, 'options');
      const { signal } = options;
      if (signal !== undefined) validateAbortSignal(signal, 'options.signal');
      checkAborted(signal);
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.stat(path, options);
        if (promise !== undefined) return await promise;
      }
      const result = await raceWithSignal(
        PromisePrototypeThen(
          binding.stat(getValidatedPath(path), options.bigint, kUsePromises, options.throwIfNoEntry),
          undefined,
          handleErrorFromBinding,
        ),
        signal,
      );

      if (!options.throwIfNoEntry && result === undefined) return undefined;

      return getStatsFromBinding(result);
    }

    async function statfs(path, options = { __proto__: null, bigint: false }) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.statfs(path, options);
        if (result !== undefined) return result;
      }

      const result = await PromisePrototypeThen(
        binding.statfs(getValidatedPath(path), options.bigint, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
      return getStatFsFromBinding(result);
    }

    async function link(existingPath, newPath) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.link(existingPath, newPath);
        if (promise !== undefined) { await promise; return; }
      }
      existingPath = getValidatedPath(existingPath, 'existingPath');
      newPath = getValidatedPath(newPath, 'newPath');
      return await PromisePrototypeThen(
        binding.link(existingPath, newPath, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function unlink(path) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.unlink(path);
        if (promise !== undefined) { await promise; return; }
      }
      return await PromisePrototypeThen(
        binding.unlink(getValidatedPath(path), kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function fchmod(handle, mode) {
      if (permission.isEnabled()) {
        throw new ERR_ACCESS_DENIED('fchmod API is disabled when Permission Model is enabled.');
      }
      mode = parseFileMode(mode, 'mode');
      return await PromisePrototypeThen(
        binding.fchmod(handle.fd, mode, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function chmod(path, mode) {
      path = getValidatedPath(path);
      mode = parseFileMode(mode, 'mode');

      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.chmod(path, mode);
        if (promise !== undefined) { await promise; return; }
      }

      return await PromisePrototypeThen(
        binding.chmod(path, mode, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function lchmod(path, mode) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.lchmod(path, mode);
        if (promise !== undefined) { await promise; return; }
      }

      if (O_SYMLINK === undefined)
        throw new ERR_METHOD_NOT_IMPLEMENTED('lchmod()');

      const fd = await open(path, O_WRONLY | O_SYMLINK);
      return handleFdClose(fchmod(fd, mode), fd.close);
    }

    async function lchown(path, uid, gid) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.lchown(path, uid, gid);
        if (promise !== undefined) { await promise; return; }
      }

      path = getValidatedPath(path);
      validateInteger(uid, 'uid', -1, kMaxUserId);
      validateInteger(gid, 'gid', -1, kMaxUserId);
      return await PromisePrototypeThen(
        binding.lchown(path, uid, gid, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function fchown(handle, uid, gid) {
      validateInteger(uid, 'uid', -1, kMaxUserId);
      validateInteger(gid, 'gid', -1, kMaxUserId);
      if (permission.isEnabled()) {
        throw new ERR_ACCESS_DENIED('fchown API is disabled when Permission Model is enabled.');
      }
      return await PromisePrototypeThen(
        binding.fchown(handle.fd, uid, gid, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function chown(path, uid, gid) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.chown(path, uid, gid);
        if (promise !== undefined) { await promise; return; }
      }

      path = getValidatedPath(path);
      validateInteger(uid, 'uid', -1, kMaxUserId);
      validateInteger(gid, 'gid', -1, kMaxUserId);
      return await PromisePrototypeThen(
        binding.chown(path, uid, gid, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function utimes(path, atime, mtime) {
      path = getValidatedPath(path);
      atime = toUnixTimestamp(atime);
      mtime = toUnixTimestamp(mtime);

      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.utimes(path, atime, mtime);
        if (promise !== undefined) { await promise; return; }
      }

      return await PromisePrototypeThen(
        binding.utimes(path, atime, mtime, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function futimes(handle, atime, mtime) {
      if (permission.isEnabled()) {
        throw new ERR_ACCESS_DENIED('futimes API is disabled when Permission Model is enabled.');
      }
      atime = toUnixTimestamp(atime, 'atime');
      mtime = toUnixTimestamp(mtime, 'mtime');
      return await PromisePrototypeThen(
        binding.futimes(handle.fd, atime, mtime, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function lutimes(path, atime, mtime) {
      path = getValidatedPath(path);
      atime = toUnixTimestamp(atime);
      mtime = toUnixTimestamp(mtime);

      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.lutimes(path, atime, mtime);
        if (promise !== undefined) { await promise; return; }
      }

      return await PromisePrototypeThen(
        binding.lutimes(path, atime, mtime, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function realpath(path, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.realpath(path, options);
        if (promise !== undefined) return await promise;
      }
      options = getOptions(options);
      return await PromisePrototypeThen(
        binding.realpath(getValidatedPath(path), options.encoding, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function mkdtemp(prefix, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const promise = h.mkdtemp(prefix, options);
        if (promise !== undefined) return await promise;
      }

      options = getOptions(options);

      prefix = getValidatedPath(prefix, 'prefix');
      warnOnNonPortableTemplate(prefix);

      return await PromisePrototypeThen(
        binding.mkdtemp(prefix, options.encoding, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );
    }

    async function mkdtempDisposable(prefix, options) {
      options = getOptions(options);

      prefix = getValidatedPath(prefix, 'prefix');
      warnOnNonPortableTemplate(prefix);

      const cwd = process.cwd();
      const path = await PromisePrototypeThen(
        binding.mkdtemp(prefix, options.encoding, kUsePromises),
        undefined,
        handleErrorFromBinding,
      );

      const fullPath = pathModule.resolve(cwd, path);

      const remove = async () => {
        const rmrf = lazyRimRaf();
        await rmrf(fullPath, {
          maxRetries: 0,
          recursive: true,
          retryDelay: 0,
        });
      };
      return {
        __proto__: null,
        path,
        remove,
        async [SymbolAsyncDispose]() {
          await remove();
        },
      };
    }

    async function writeFile(path, data, options) {
      options = getOptions(options, {
        encoding: 'utf8',
        mode: 0o666,
        flag: 'w',
        flush: false,
      });
      const flush = options.flush ?? false;
      validateBoolean(flush, 'options.flush');
      parseFileMode(options.mode, 'mode', 0o666);

      const h = vfsState.handlers;
      if (h !== null) {
        checkAborted(options.signal);
        const promise = h.writeFile(path, data, options);
        if (promise !== undefined) { await promise; return; }
      }

      const flag = options.flag || 'w';

      if (!isArrayBufferView(data) && !isCustomIterable(data)) {
        validateStringAfterArrayBufferView(data, 'data');
        data = Buffer.from(data, options.encoding || 'utf8');
      }

      validateAbortSignal(options.signal);
      if (path instanceof FileHandle)
        return writeFileHandle(path, data, options.signal, options.encoding);

      checkAborted(options.signal);

      if (!flush && !isCustomIterable(data) && data.byteLength <= kWriteFileMaxChunkSize) {
        path = getValidatedPath(path);
        await writeFileInOneRoundTrip(path, stringToFlags(flag, 'options.flag'),
                                      parseFileMode(options.mode, 'mode', 0o666), data);
        checkAborted(options.signal);
        return;
      }

      const fd = await open(path, flag, options.mode);
      let writeOp = writeFileHandle(fd, data, options.signal, options.encoding);

      if (flush) {
        writeOp = handleFdSync(writeOp, fd);
      }

      return handleFdClose(writeOp, fd.close);
    }

    function writeFileInOneRoundTrip(path, flagsNumber, mode, data) {
      return new Promise((resolve, reject) => {
        const job = new binding.WriteFileJob(path, flagsNumber, mode, data);
        job.ondone = (err) => {
          if (err != null) {
            ErrorCaptureStackTrace(err, writeFileInOneRoundTrip);
            reject(err);
          } else {
            resolve();
          }
        };
        const accessError = job.run(path);
        if (accessError !== undefined) {
          ErrorCaptureStackTrace(accessError, writeFileInOneRoundTrip);
          reject(accessError);
        }
      });
    }

    function isCustomIterable(obj) {
      return isIterable(obj) && !isArrayBufferView(obj) && typeof obj !== 'string';
    }

    async function appendFile(path, data, options) {
      options = getOptions(options, { encoding: 'utf8', mode: 0o666, flag: 'a' });
      parseFileMode(options.mode, 'mode', 0o666);

      const h = vfsState.handlers;
      if (h !== null) {
        checkAborted(options.signal);
        const promise = h.appendFile(path, data, options);
        if (promise !== undefined) { await promise; return; }
      }
      options = copyObject(options);
      options.flag ||= 'a';
      return writeFile(path, data, options);
    }

    async function readFile(path, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        checkAborted(options?.signal);
        const result = h.readFile(path, options);
        if (result !== undefined) return result;
      }
      options = getOptions(options, { flag: 'r' });
      validateReadFileBufferOptions(options);
      const flag = options.flag || 'r';

      if (path instanceof FileHandle)
        return readFileHandle(path, options);

      checkAborted(options.signal);

      if (options.buffer === undefined && vfsState.handlers === null) {

        path = getValidatedPath(path);
        const { 0: buffer, 1: fd, 2: size } = await readFileInOneRoundTrip(path, stringToFlags(flag));
        if (fd === -1) {
          checkAborted(options.signal);
          return options.encoding ? buffer.toString(options.encoding) : buffer;
        }
        const filehandle = new FileHandle(new binding.FileHandle(fd));
        return handleFdClose(readFileHandle(filehandle, options, size), filehandle.close);
      }

      const fd = await open(path, flag, 0o666);
      return handleFdClose(readFileHandle(fd, options), fd.close);
    }

    function readFileInOneRoundTrip(path, flagsNumber) {
      return new Promise((resolve, reject) => {
        const job = new binding.ReadFileJob(path, flagsNumber, kReadFileBufferLength);
        job.ondone = (err, buffer, fd, size, closeErr) => {
          const error = err ?? closeErr;
          if (error != null) {
            ErrorCaptureStackTrace(error, readFileInOneRoundTrip);
            reject(error);
          } else {
            resolve([buffer, fd, size]);
          }
        };
        const accessError = job.run(path);
        if (accessError !== undefined) {
          ErrorCaptureStackTrace(accessError, readFileInOneRoundTrip);
          reject(accessError);
        }
      });
    }

    async function* _watch(filename, options = kEmptyObject) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.promisesWatch(filename, options);
        if (result !== undefined) {
          yield* result;
          return;
        }
      }
      validateObject(options, 'options');

      if (options.recursive != null) {
        validateBoolean(options.recursive, 'options.recursive');

        if (options.recursive && !isMacOS && !isWindows) {
          const watcher = new nonNativeWatcher.FSWatcher(options);
          watcher[kFSWatchStart](filename);
          yield* watcher;
          return;
        }
      }

      yield* watch(filename, options);
    }

    const lazyGlob = getLazy(() => require('internal/fs/glob').Glob);
    async function* glob(pattern, options) {
      const Glob = lazyGlob();
      yield* new Glob(pattern, options).glob();
    }

    module.exports = {
      exports: {
        access,
        copyFile,
        cp,
        glob,
        open,
        opendir: promisify(opendir),
        rename,
        truncate,
        rm,
        rmdir,
        mkdir,
        readdir,
        readlink,
        symlink,
        lstat,
        stat,
        statfs,
        link,
        unlink,
        chmod,
        lchmod,
        lchown,
        chown,
        utimes,
        lutimes,
        realpath,
        mkdtemp,
        mkdtempDisposable,
        writeFile,
        appendFile,
        readFile,
        watch: _watch,
        constants,
      },

      FileHandle,
      kHandle,
      kLocked,
      kRef,
      kUnref,
    };
  },

  "internal/fs/streams": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Array,
      FunctionPrototypeBind,
      FunctionPrototypeCall,
      MathMin,
      ObjectDefineProperty,
      ObjectSetPrototypeOf,
      PromisePrototypeThen,
      ReflectApply,
      Symbol,
    } = primordials;

    const {
      ERR_FEATURE_UNAVAILABLE_ON_PLATFORM,
      ERR_INCOMPATIBLE_OPTION_PAIR,
      ERR_INVALID_ARG_TYPE,
      ERR_METHOD_NOT_IMPLEMENTED,
      ERR_MISSING_OPTION,
      ERR_OUT_OF_RANGE,
      ERR_STREAM_DESTROYED,
      ERR_SYSTEM_ERROR,
    } = require('internal/errors').codes;
    const {
      isWindows,
      kEmptyObject,
    } = require('internal/util');
    const {
      validateBoolean,
      validateFunction,
      validateInteger,
      validateThisInternalField,
    } = require('internal/validators');
    const { errorOrDestroy } = require('internal/streams/destroy');
    const fs = require('fs');
    const { kRef, kUnref, FileHandle } = require('internal/fs/promises');
    const { Buffer } = require('buffer');
    const {
      copyObject,
      getOptions,
      getValidatedFd,
      validatePath,
    } = require('internal/fs/utils');
    const { Readable, Writable, finished } = require('stream');
    const { toPathIfFileURL } = require('internal/url');
    const binding = internalBinding('fs');
    const { O_RDONLY, O_WRONLY } = internalBinding('constants').fs;
    const kIoDone = Symbol('kIoDone');
    const kIsPerformingIO = Symbol('kIsPerformingIO');

    const kFs = Symbol('kFs');
    const kHandle = Symbol('kHandle');

    function _construct(callback) {
      const stream = this;
      if (typeof stream.fd === 'number') {
        callback();
        return;
      }

      if (typeof stream.open === 'function') {

        const orgEmit = stream.emit;
        stream.emit = function(...args) {
          if (args[0] === 'open') {
            this.emit = orgEmit;
            callback();
            ReflectApply(orgEmit, this, args);
          } else if (args[0] === 'error') {
            this.emit = orgEmit;
            callback(args[1]);
          } else {
            ReflectApply(orgEmit, this, args);
          }
        };
        stream.open();
      } else {
        stream[kFs].open(stream.path, stream.flags, stream.mode, (er, fd) => {
          if (er) {
            callback(er);
          } else {
            stream.fd = fd;
            callback();
            stream.emit('open', stream.fd);
            stream.emit('ready');
          }
        });
      }
    }

    const FileHandleOperations = (handle) => {
      return {
        open: (path, flags, mode, cb) => {
          throw new ERR_METHOD_NOT_IMPLEMENTED('open()');
        },
        close: (fd, cb) => {
          handle[kUnref]();
          PromisePrototypeThen(handle.close(),
                               () => cb(), cb);
        },
        fsync: (fd, cb) => {
          PromisePrototypeThen(handle.sync(), () => cb(), cb);
        },
        read: (fd, buf, offset, length, pos, cb) => {
          PromisePrototypeThen(handle.read(buf, offset, length, pos),
                               (r) => cb(null, r.bytesRead, r.buffer),
                               (err) => cb(err, 0, buf));
        },
        write: (fd, buf, offset, length, pos, cb) => {
          PromisePrototypeThen(handle.write(buf, offset, length, pos),
                               (r) => cb(null, r.bytesWritten, r.buffer),
                               (err) => cb(err, 0, buf));
        },
        writev: (fd, buffers, pos, cb) => {
          PromisePrototypeThen(handle.writev(buffers, pos),
                               (r) => cb(null, r.bytesWritten, r.buffers),
                               (err) => cb(err, 0, buffers));
        },
      };
    };

    function close(stream, err, cb) {
      if (stream.fd == null) {
        cb(err);
      } else if (stream.flush) {
        stream[kFs].fsync(stream.fd, (flushErr) => {
          _close(stream, err || flushErr, cb);
        });
      } else {
        _close(stream, err, cb);
      }
    }

    function _close(stream, err, cb) {
      stream[kFs].close(stream.fd, (er) => {
        cb(er || err);
      });
      stream.fd = null;
    }

    function importFd(stream, options) {
      if (typeof options.fd === 'number') {

        stream[kFs] = options.fs || fs;
        return options.fd;
      } else if (typeof options.fd === 'object' &&
                 options.fd instanceof FileHandle) {

        if (options.fs) {

          throw new ERR_METHOD_NOT_IMPLEMENTED('FileHandle with fs');
        }
        stream[kHandle] = options.fd;
        stream[kFs] = FileHandleOperations(stream[kHandle]);
        stream[kHandle][kRef]();
        options.fd.on('close', FunctionPrototypeBind(stream.close, stream));
        return options.fd.fd;
      }

      throw new ERR_INVALID_ARG_TYPE('options.fd',
                                     ['number', 'FileHandle'], options.fd);
    }

    function importWindowsHandle(stream, options, flags) {
      if (options.windowsHandle == null) {
        throw new ERR_MISSING_OPTION('options.windowsHandle');
      }
      if (!isWindows) {
        throw new ERR_FEATURE_UNAVAILABLE_ON_PLATFORM('windowsHandle');
      }
      if (options.fs) {

        throw new ERR_METHOD_NOT_IMPLEMENTED('windowsHandle with fs');
      }
      if (typeof options.windowsHandle !== 'bigint') {
        throw new ERR_INVALID_ARG_TYPE('options.windowsHandle', 'bigint',
                                       options.windowsHandle);
      }
      stream[kFs] = fs;
      return binding.handleToFd(options.windowsHandle, flags);
    }

    function ReadStream(path, options) {
      if (!(this instanceof ReadStream))
        return new ReadStream(path, options);

      options = copyObject(getOptions(options, kEmptyObject));
      if (options.highWaterMark === undefined)
        options.highWaterMark = 64 * 1024;

      if (options.autoDestroy === undefined) {
        options.autoDestroy = false;
      }

      if (options.fd != null && options.windowsHandle != null) {
        throw new ERR_INCOMPATIBLE_OPTION_PAIR('windowsHandle', 'fd');
      } else if (options.windowsHandle != null) {
        this.fd = getValidatedFd(importWindowsHandle(this, options, O_RDONLY));
      } else if (options.fd == null) {
        this.fd = null;
        this[kFs] = options.fs || fs;
        validateFunction(this[kFs].open, 'options.fs.open');

        this.path = toPathIfFileURL(path);
        this.flags = options.flags === undefined ? 'r' : options.flags;
        this.mode = options.mode === undefined ? 0o666 : options.mode;

        validatePath(this.path);
      } else {
        this.fd = getValidatedFd(importFd(this, options));
      }

      options.autoDestroy = options.autoClose === undefined ?
        true : options.autoClose;

      validateFunction(this[kFs].read, 'options.fs.read');

      if (options.autoDestroy) {
        validateFunction(this[kFs].close, 'options.fs.close');
      }

      this.start = options.start;
      this.end = options.end;
      this.pos = undefined;
      this.bytesRead = 0;
      this[kIsPerformingIO] = false;

      if (this.start !== undefined) {
        validateInteger(this.start, 'start', 0);

        this.pos = this.start;
      }

      if (this.end === undefined) {
        this.end = Infinity;
      } else if (this.end !== Infinity) {
        validateInteger(this.end, 'end', 0);

        if (this.start !== undefined && this.start > this.end) {
          throw new ERR_OUT_OF_RANGE(
            'start',
            `<= "end" (here: ${this.end})`,
            this.start,
          );
        }
      }

      FunctionPrototypeCall(Readable, this, options);
    }
    ObjectSetPrototypeOf(ReadStream.prototype, Readable.prototype);
    ObjectSetPrototypeOf(ReadStream, Readable);

    ObjectDefineProperty(ReadStream.prototype, 'autoClose', {
      __proto__: null,
      get() {
        validateThisInternalField(this, kFs, 'ReadStream');
        return this._readableState.autoDestroy;
      },
      set(val) {
        validateThisInternalField(this, kFs, 'ReadStream');
        this._readableState.autoDestroy = val;
      },
    });

    ReadStream.prototype._construct = _construct;

    ReadStream.prototype._read = function(n) {
      n = this.pos !== undefined ?
        MathMin(this.end - this.pos + 1, n) :
        MathMin(this.end - this.bytesRead + 1, n);

      if (n <= 0) {
        this.push(null);
        return;
      }

      const buf = Buffer.allocUnsafeSlow(n);

      this[kIsPerformingIO] = true;
      this[kFs]
        .read(this.fd, buf, 0, n, this.pos, (er, bytesRead, buf) => {
          this[kIsPerformingIO] = false;

          if (this.destroyed) {
            this.emit(kIoDone, er);
            return;
          }

          if (er) {
            errorOrDestroy(this, er);
          } else if (bytesRead > 0) {
            if (this.pos !== undefined) {
              this.pos += bytesRead;
            }

            this.bytesRead += bytesRead;

            if (bytesRead !== buf.length) {

              const dst = Buffer.allocUnsafeSlow(bytesRead);
              buf.copy(dst, 0, 0, bytesRead);
              buf = dst;
            }

            this.push(buf);
          } else {
            this.push(null);
          }
        });
    };

    ReadStream.prototype._destroy = function(err, cb) {

      if (this[kIsPerformingIO]) {
        this.once(kIoDone, (er) => close(this, err || er, cb));
      } else {
        close(this, err, cb);
      }
    };

    ReadStream.prototype.close = function(cb) {
      if (typeof cb === 'function') finished(this, cb);
      this.destroy();
    };

    ObjectDefineProperty(ReadStream.prototype, 'pending', {
      __proto__: null,
      get() { return this.fd === null; },
      configurable: true,
    });

    function WriteStream(path, options) {
      if (!(this instanceof WriteStream))
        return new WriteStream(path, options);

      options = copyObject(getOptions(options, kEmptyObject));

      options.decodeStrings = true;

      if (options.fd != null && options.windowsHandle != null) {
        throw new ERR_INCOMPATIBLE_OPTION_PAIR('windowsHandle', 'fd');
      } else if (options.windowsHandle != null) {
        this.fd = getValidatedFd(importWindowsHandle(this, options, O_WRONLY));
      } else if (options.fd == null) {
        this.fd = null;
        this[kFs] = options.fs || fs;
        validateFunction(this[kFs].open, 'options.fs.open');

        this.path = toPathIfFileURL(path);
        this.flags = options.flags === undefined ? 'w' : options.flags;
        this.mode = options.mode === undefined ? 0o666 : options.mode;

        validatePath(this.path);
      } else {
        this.fd = getValidatedFd(importFd(this, options));
      }

      options.autoDestroy = options.autoClose === undefined ?
        true : options.autoClose;

      if (!this[kFs].write && !this[kFs].writev) {
        throw new ERR_INVALID_ARG_TYPE('options.fs.write', 'function',
                                       this[kFs].write);
      }

      if (this[kFs].write) {
        validateFunction(this[kFs].write, 'options.fs.write');
      }

      if (this[kFs].writev) {
        validateFunction(this[kFs].writev, 'options.fs.writev');
      }

      if (options.autoDestroy) {
        validateFunction(this[kFs].close, 'options.fs.close');
      }

      this.flush = options.flush;
      if (this.flush == null) {
        this.flush = false;
      } else {
        validateBoolean(this.flush, 'options.flush');
        validateFunction(this[kFs].fsync, 'options.fs.fsync');
      }

      if (!this[kFs].write) {
        this._write = null;
      }
      if (!this[kFs].writev) {
        this._writev = null;
      }

      this.start = options.start;
      this.pos = undefined;
      this.bytesWritten = 0;
      this[kIsPerformingIO] = false;

      if (this.start !== undefined) {
        validateInteger(this.start, 'start', 0);

        this.pos = this.start;
      }

      FunctionPrototypeCall(Writable, this, options);

      if (options.encoding)
        this.setDefaultEncoding(options.encoding);
    }
    ObjectSetPrototypeOf(WriteStream.prototype, Writable.prototype);
    ObjectSetPrototypeOf(WriteStream, Writable);

    ObjectDefineProperty(WriteStream.prototype, 'autoClose', {
      __proto__: null,
      get() {
        validateThisInternalField(this, kFs, 'WriteStream');
        return this._writableState.autoDestroy;
      },
      set(val) {
        validateThisInternalField(this, kFs, 'WriteStream');
        this._writableState.autoDestroy = val;
      },
    });

    WriteStream.prototype._construct = _construct;

    function writeAll(data, size, pos, cb, retries = 0) {
      this[kFs].write(this.fd, data, 0, size, pos, (er, bytesWritten, buffer) => {

        if (er?.code === 'EAGAIN') {
          er = null;
          bytesWritten = 0;
        }

        if (this.destroyed || er) {
          return cb(er || new ERR_STREAM_DESTROYED('write'));
        }

        this.bytesWritten += bytesWritten;

        retries = bytesWritten ? 0 : retries + 1;
        size -= bytesWritten;
        pos += bytesWritten;

        if (retries > 5) {
          cb(new ERR_SYSTEM_ERROR('write failed'));
        } else if (size) {
          writeAll.call(this, buffer.slice(bytesWritten), size, pos, cb, retries);
        } else {
          cb();
        }
      });
    }

    function writevAll(chunks, size, pos, cb, retries = 0) {
      this[kFs].writev(this.fd, chunks, this.pos, (er, bytesWritten, buffers) => {

        if (er?.code === 'EAGAIN') {
          er = null;
          bytesWritten = 0;
        }

        if (this.destroyed || er) {
          return cb(er || new ERR_STREAM_DESTROYED('writev'));
        }

        this.bytesWritten += bytesWritten;

        retries = bytesWritten ? 0 : retries + 1;
        size -= bytesWritten;
        pos += bytesWritten;

        if (retries > 5) {
          cb(new ERR_SYSTEM_ERROR('writev failed'));
        } else if (size) {
          writevAll.call(this, [Buffer.concat(buffers).slice(bytesWritten)], size, pos, cb, retries);
        } else {
          cb();
        }
      });
    }

    WriteStream.prototype._write = function(data, encoding, cb) {
      this[kIsPerformingIO] = true;
      writeAll.call(this, data, data.length, this.pos, (er) => {
        this[kIsPerformingIO] = false;
        if (this.destroyed) {

          cb(er);
          return this.emit(kIoDone, er);
        }

        cb(er);
      });

      if (this.pos !== undefined)
        this.pos += data.length;
    };

    WriteStream.prototype._writev = function(data, cb) {
      const len = data.length;
      const chunks = new Array(len);
      let size = 0;

      for (let i = 0; i < len; i++) {
        const chunk = data[i].chunk;

        chunks[i] = chunk;
        size += chunk.length;
      }

      this[kIsPerformingIO] = true;
      writevAll.call(this, chunks, size, this.pos, (er) => {
        this[kIsPerformingIO] = false;
        if (this.destroyed) {

          cb(er);
          return this.emit(kIoDone, er);
        }

        cb(er);
      });

      if (this.pos !== undefined)
        this.pos += size;
    };

    WriteStream.prototype._destroy = function(err, cb) {

      if (this[kIsPerformingIO]) {
        this.once(kIoDone, (er) => close(this, err || er, cb));
      } else {
        close(this, err, cb);
      }
    };

    WriteStream.prototype.close = function(cb) {
      if (cb) {
        if (this.closed) {
          process.nextTick(cb);
          return;
        }
        this.on('close', cb);
      }

      if (!this.autoClose) {
        this.on('finish', this.destroy);
      }

      this.end();
    };

    WriteStream.prototype.destroySoon = WriteStream.prototype.end;

    ObjectDefineProperty(WriteStream.prototype, 'pending', {
      __proto__: null,
      get() { return this.fd === null; },
      configurable: true,
    });

    module.exports = {
      ReadStream,
      WriteStream,
    };
  },

  "internal/fs/dir": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      ArrayPrototypeShift,
      FunctionPrototypeBind,
      ObjectDefineProperties,
      PromiseReject,
      SymbolAsyncDispose,
      SymbolAsyncIterator,
      SymbolDispose,
    } = primordials;

    const pathModule = require('path');
    const binding = internalBinding('fs');
    const dirBinding = internalBinding('fs_dir');
    const {
      codes: {
        ERR_DIR_CLOSED,
        ERR_DIR_CONCURRENT_OPERATION,
        ERR_INVALID_THIS,
        ERR_MISSING_ARGS,
      },
    } = require('internal/errors');

    const { FSReqCallback } = binding;
    const {
      promisify,
    } = require('internal/util');
    const {
      getDirent,
      getOptions,
      getValidatedPath,
      vfsState,
    } = require('internal/fs/utils');
    const {
      validateFunction,
      validateUint32,
    } = require('internal/validators');

    class Dir {
      #handle;
      #path;
      #bufferedEntries = [];
      #closed = false;
      #options;
      #readPromisified;
      #closePromisified;
      #operationQueue = null;
      #handlerQueue = [];

      constructor(handle, path, options) {
        if (handle == null) throw new ERR_MISSING_ARGS('handle');
        this.#handle = handle;
        this.#path = path;
        this.#options = {
          bufferSize: 32,
          ...getOptions(options, {
            encoding: 'utf8',
          }),
        };

        try {
          validateUint32(this.#options.bufferSize, 'options.bufferSize', true);
        } catch (validationError) {

          this.#handle.close();
          throw validationError;
        }

        this.#readPromisified = FunctionPrototypeBind(
          promisify(this.#readImpl), this, false);
        this.#closePromisified = FunctionPrototypeBind(
          promisify(this.close), this);
      }

      get path() {
        if (!(#path in this))
          throw new ERR_INVALID_THIS('Dir');
        return this.#path;
      }

      #processHandlerQueue() {
        while (this.#handlerQueue.length > 0) {
          const handler = ArrayPrototypeShift(this.#handlerQueue);
          const { handle, path } = handler;

          const result = handle.read(
            this.#options.encoding,
            this.#options.bufferSize,
          );

          if (result !== null) {
            this.#processReadResult(path, result);
            if (result.length > 0) {
              ArrayPrototypePush(this.#handlerQueue, handler);
            }
          } else {
            handle.close();
          }

          if (this.#bufferedEntries.length > 0) {
            break;
          }
        }

        return this.#bufferedEntries.length > 0;
      }

      read(callback) {
        return arguments.length === 0 ? this.#readPromisified() : this.#readImpl(true, callback);
      }

      #readImpl(maybeSync, callback) {
        if (this.#closed === true) {
          throw new ERR_DIR_CLOSED();
        }

        if (callback === undefined) {
          return this.#readPromisified();
        }

        validateFunction(callback, 'callback');

        if (this.#operationQueue !== null) {
          ArrayPrototypePush(this.#operationQueue, () => {
            this.#readImpl(maybeSync, callback);
          });
          return;
        }

        if (this.#processHandlerQueue()) {
          try {
            const dirent = ArrayPrototypeShift(this.#bufferedEntries);

            if (this.#options.recursive && dirent.isDirectory()) {
              this.#readSyncRecursive(dirent);
            }

            if (maybeSync)
              process.nextTick(callback, null, dirent);
            else
              callback(null, dirent);
            return;
          } catch (error) {
            return callback(error);
          }
        }

        const req = new FSReqCallback();
        req.oncomplete = (err, result) => {
          process.nextTick(() => {
            const queue = this.#operationQueue;
            this.#operationQueue = null;
            for (const op of queue) op();
          });

          if (err || result === null) {
            return callback(err, result);
          }

          try {
            this.#processReadResult(this.#path, result);
            const dirent = ArrayPrototypeShift(this.#bufferedEntries);
            if (this.#options.recursive && dirent.isDirectory()) {
              this.#readSyncRecursive(dirent);
            }
            callback(null, dirent);
          } catch (error) {
            callback(error);
          }
        };

        this.#operationQueue = [];
        this.#handle.read(
          this.#options.encoding,
          this.#options.bufferSize,
          req,
        );
      }

      #processReadResult(path, result) {
        for (let i = 0; i < result.length; i += 2) {
          ArrayPrototypePush(
            this.#bufferedEntries,
            getDirent(
              path,
              result[i],
              result[i + 1],
            ),
          );
        }
      }

      #readSyncRecursive(dirent) {
        const path = pathModule.join(dirent.parentPath, dirent.name);
        const handle = dirBinding.opendir(
          path,
          this.#options.encoding,
        );

        if (handle === undefined) {
          return;
        }

        ArrayPrototypePush(this.#handlerQueue, { handle, path });
      }

      readSync() {
        if (this.#closed === true) {
          throw new ERR_DIR_CLOSED();
        }

        if (this.#operationQueue !== null) {
          throw new ERR_DIR_CONCURRENT_OPERATION();
        }

        if (this.#processHandlerQueue()) {
          const dirent = ArrayPrototypeShift(this.#bufferedEntries);
          if (this.#options.recursive && dirent.isDirectory()) {
            this.#readSyncRecursive(dirent);
          }
          return dirent;
        }

        const result = this.#handle.read(
          this.#options.encoding,
          this.#options.bufferSize,
        );

        if (result === null) {
          return result;
        }

        this.#processReadResult(this.#path, result);

        const dirent = ArrayPrototypeShift(this.#bufferedEntries);
        if (this.#options.recursive && dirent.isDirectory()) {
          this.#readSyncRecursive(dirent);
        }
        return dirent;
      }

      close(callback) {
        if (callback === undefined) {
          if (this.#closed === true) {
            return PromiseReject(new ERR_DIR_CLOSED());
          }
          return this.#closePromisified();
        }

        validateFunction(callback, 'callback');

        if (this.#closed === true) {
          process.nextTick(callback, new ERR_DIR_CLOSED());
          return;
        }

        if (this.#operationQueue !== null) {
          ArrayPrototypePush(this.#operationQueue, () => {
            this.close(callback);
          });
          return;
        }

        while (this.#handlerQueue.length > 0) {
          const handler = ArrayPrototypeShift(this.#handlerQueue);
          handler.handle.close();
        }

        this.#closed = true;
        const req = new FSReqCallback();
        req.oncomplete = callback;
        this.#handle.close(req);
      }

      closeSync() {
        if (this.#closed === true) {
          throw new ERR_DIR_CLOSED();
        }

        if (this.#operationQueue !== null) {
          throw new ERR_DIR_CONCURRENT_OPERATION();
        }

        while (this.#handlerQueue.length > 0) {
          const handler = ArrayPrototypeShift(this.#handlerQueue);
          handler.handle.close();
        }

        this.#closed = true;
        this.#handle.close();
      }

      async* entries() {
        try {
          while (true) {
            const result = await this.#readPromisified();
            if (result === null) {
              break;
            }
            yield result;
          }
        } finally {
          await this.#closePromisified();
        }
      }

      [SymbolDispose]() {
        if (this.#closed) return;
        this.closeSync();
      }

      async [SymbolAsyncDispose]() {
        if (this.#closed) return;
        await this.#closePromisified();
      }
    }

    ObjectDefineProperties(Dir.prototype, {
      [SymbolAsyncIterator]: {
        __proto__: null,
        enumerable: false,
        writable: true,
        configurable: true,
        value: Dir.prototype.entries,
      },
    });

    function opendir(path, options, callback) {
      callback = typeof options === 'function' ? options : callback;
      validateFunction(callback, 'callback');

      const h = vfsState.handlers;
      if (h !== null) {
        try {
          const result = h.opendirSync(path, options);
          if (result !== undefined) {
            process.nextTick(callback, null, result);
            return;
          }
        } catch (err) {
          process.nextTick(callback, err);
          return;
        }
      }

      path = getValidatedPath(path);
      options = getOptions(options, {
        encoding: 'utf8',
      });

      function opendirCallback(error, handle) {
        if (error) {
          callback(error);
        } else {
          callback(null, new Dir(handle, path, options));
        }
      }

      const req = new FSReqCallback();
      req.oncomplete = opendirCallback;

      dirBinding.opendir(
        path,
        options.encoding,
        req,
      );
    }

    function opendirSync(path, options) {
      const h = vfsState.handlers;
      if (h !== null) {
        const result = h.opendirSync(path, options);
        if (result !== undefined) return result;
      }

      path = getValidatedPath(path);
      options = getOptions(options, { encoding: 'utf8' });

      const handle = dirBinding.opendirSync(path);

      return new Dir(handle, path, options);
    }

    module.exports = {
      Dir,
      opendir,
      opendirSync,
    };
  },

  "internal/fs/rimraf": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Promise,
      SafeSet,
    } = primordials;

    const { Buffer } = require('buffer');
    const fs = require('fs');
    const {
      chmod,
      lstat,
      readdir,
      rmdir,
      stat,
      unlink,
    } = fs;
    const { sep } = require('path');
    const { setTimeout } = require('timers');
    const { isWindows } = require('internal/util');
    const notEmptyErrorCodes = isWindows ?
      new SafeSet(['ENOTEMPTY', 'EEXIST']) :
      new SafeSet(['ENOTEMPTY', 'EEXIST', 'EPERM']);
    const retryErrorCodes = new SafeSet(
      ['EBUSY', 'EMFILE', 'ENFILE', 'ENOTEMPTY', 'EPERM']);
    const epermHandler = isWindows ? fixWinEPERM : _rmdir;
    const readdirEncoding = 'buffer';
    const separator = Buffer.from(sep);

    function rimraf(path, options, callback) {
      let retries = 0;

      _rimraf(path, options, function CB(err) {
        if (err) {
          if (retryErrorCodes.has(err.code) && retries < options.maxRetries) {
            retries++;
            const delay = retries * options.retryDelay;
            return setTimeout(_rimraf, delay, path, options, CB);
          }

          if (err.code === 'ENOENT')
            err = null;
        }

        callback(err);
      });
    }

    function _rimraf(path, options, callback) {

      lstat(path, (err, stats) => {
        if (err) {
          if (err.code === 'ENOENT')
            return callback(null);

          if (isWindows && err.code === 'EPERM')
            return fixWinEPERM(path, options, err, callback);
        } else if (stats.isDirectory()) {
          return _rmdir(path, options, err, callback);
        }

        unlink(path, (err) => {
          if (err) {
            if (err.code === 'ENOENT')
              return callback(null);
            if (err.code === 'EISDIR')
              return _rmdir(path, options, err, callback);
            if (err.code === 'EPERM') {
              return epermHandler(path, options, err, callback);
            }
          }

          return callback(err);
        });
      });
    }

    function fixWinEPERM(path, options, originalErr, callback) {
      chmod(path, 0o666, (err) => {
        if (err)
          return callback(err.code === 'ENOENT' ? null : originalErr);

        stat(path, (err, stats) => {
          if (err)
            return callback(err.code === 'ENOENT' ? null : originalErr);

          if (stats.isDirectory())
            _rmdir(path, options, originalErr, callback);
          else
            unlink(path, callback);
        });
      });
    }

    function _rmdir(path, options, originalErr, callback) {
      rmdir(path, (err) => {
        if (err) {
          if (notEmptyErrorCodes.has(err.code))
            return _rmchildren(path, options, callback);
          if (err.code === 'ENOTDIR')
            return callback(originalErr);
        }

        callback(err);
      });
    }

    function _rmchildren(path, options, callback) {
      const pathBuf = Buffer.from(path);

      readdir(pathBuf, readdirEncoding, (err, files) => {
        if (err)
          return callback(err);

        let numFiles = files.length;

        if (numFiles === 0)
          return rmdir(path, callback);

        let done = false;

        const childPathPrefix = Buffer.concat([pathBuf, separator]);

        for (let i = 0; i < files.length; i++) {
          const childPath = Buffer.concat([childPathPrefix, files[i]]);

          rimraf(childPath, options, (err) => {
            if (done)
              return;

            if (err) {
              done = true;
              return callback(err);
            }

            numFiles--;
            if (numFiles === 0)
              rmdir(path, callback);
          });
        }
      });
    }

    function rimrafPromises(path, options) {
      return new Promise((resolve, reject) => {
        rimraf(path, options, (err) => {
          if (err)
            return reject(err);

          resolve();
        });
      });
    }

    module.exports = { rimraf, rimrafPromises };
  },

  "internal/fs/read/context": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      FunctionPrototypeCall,
      MathMin,
    } = primordials;

    const {
      constants: {
        kReadFileBufferLength,
        kReadFileUnknownBufferLength,
      },
      createReadFileBufferTooSmallError,
      getReadFileBuffer,
      getReadFileBufferByteLengthName,
    } = require('internal/fs/utils');

    const { Buffer } = require('buffer');

    const { FSReqCallback, close, read } = internalBinding('fs');

    const {
      AbortError,
      aggregateTwoErrors,
    } = require('internal/errors');

    function readFileAfterRead(err, bytesRead) {
      const context = this.context;

      if (err)
        return context.close(err);

      if (context.checkOverflow) {
        context.checkOverflow = false;

        if (bytesRead !== 0) {
          return context.close(createReadFileBufferTooSmallError(
            context.bufferByteLengthName,
            context.buffer.byteLength,
          ));
        }

        return context.close();
      }

      context.pos += bytesRead;

      if (context.userBuffer) {
        if (context.pos === context.size || bytesRead === 0) {
          context.close();
        } else {
          context.read();
        }
        return;
      }

      if (context.pos === context.size || bytesRead === 0) {
        context.close();
      } else {
        if (context.size === 0) {

          const buffer = bytesRead === kReadFileUnknownBufferLength ?
            context.buffer : context.buffer.slice(0, bytesRead);
          ArrayPrototypePush(context.buffers, buffer);
        }
        context.read();
      }
    }

    function readFileAfterClose(err) {
      const context = this.context;
      const callback = context.callback;
      let buffer = null;

      if (context.err || err)
        return callback(aggregateTwoErrors(err, context.err));

      try {
        if (context.userBuffer) {
          buffer = context.buffer.subarray(0, context.pos);
        } else if (context.size === 0) {
          buffer = Buffer.concat(context.buffers, context.pos);
        } else if (context.pos < context.size) {
          buffer = context.buffer.slice(0, context.pos);
        } else {
          buffer = context.buffer;
        }

        if (context.encoding)
          buffer = buffer.toString(context.encoding);
      } catch (err) {
        return callback(err);
      }

      callback(null, buffer);
    }

    class ReadFileContext {
      constructor(callback, options) {
        this.fd = undefined;
        this.isUserFd = undefined;
        this.size = 0;
        this.callback = callback;
        this.buffers = null;
        this.buffer = null;
        this.pos = 0;
        this.encoding = options.encoding;
        this.options = options;
        this.err = null;
        this.signal = undefined;
        this.userBuffer = false;
        this.bufferByteLengthName = null;
        this.overflowBuffer = null;
        this.checkOverflow = false;
      }

      prepare() {
        const buffer = getReadFileBuffer(this.options, this.size);

        if (buffer !== undefined) {
          this.buffer = buffer;
          this.userBuffer = true;
          this.bufferByteLengthName = getReadFileBufferByteLengthName(this.options);
          return;
        }

        if (this.size === 0) {
          this.buffers = [];
        } else {
          this.buffer = Buffer.allocUnsafeSlow(this.size);
        }
      }

      read() {
        let buffer;
        let offset;
        let length;

        if (this.signal?.aborted) {
          return this.close(
            new AbortError(undefined, { cause: this.signal.reason }));
        }

        if (this.userBuffer) {
          if (this.size === 0) {
            buffer = this.buffer;
            offset = this.pos;
            length = this.buffer.byteLength - this.pos;

            if (length === 0) {
              buffer = this.overflowBuffer ??= Buffer.allocUnsafeSlow(1);
              offset = 0;
              length = 1;
              this.checkOverflow = true;
            }
          } else {
            buffer = this.buffer;
            offset = this.pos;
            length = MathMin(kReadFileBufferLength, this.size - this.pos);
          }
        } else if (this.size === 0) {
          buffer = Buffer.allocUnsafeSlow(kReadFileUnknownBufferLength);
          offset = 0;
          length = kReadFileUnknownBufferLength;
          this.buffer = buffer;
        } else {
          buffer = this.buffer;
          offset = this.pos;
          length = MathMin(kReadFileBufferLength, this.size - this.pos);
        }

        const req = new FSReqCallback();
        req.oncomplete = readFileAfterRead;
        req.context = this;

        read(this.fd, buffer, offset, length, -1, req);
      }

      close(err) {
        if (this.isUserFd) {
          process.nextTick(function tick(context) {
            FunctionPrototypeCall(readFileAfterClose, { context }, null);
          }, this);
          return;
        }

        const req = new FSReqCallback();
        req.oncomplete = readFileAfterClose;
        req.context = this;
        this.err = err;

        close(this.fd, req);
      }
    }

    module.exports = ReadFileContext;
  },

  "internal/fs/sync_write_stream": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeCall,
      ObjectSetPrototypeOf,
    } = primordials;
    const { kEmptyObject } = require('internal/util');

    const { Writable } = require('stream');
    const { closeSync, writeSync } = require('fs');

    function SyncWriteStream(fd, options) {
      FunctionPrototypeCall(Writable, this, { autoDestroy: true });

      options ||= kEmptyObject;

      this.fd = fd;
      this.readable = false;
      this.autoClose = options.autoClose === undefined ? true : options.autoClose;
    }

    ObjectSetPrototypeOf(SyncWriteStream.prototype, Writable.prototype);
    ObjectSetPrototypeOf(SyncWriteStream, Writable);

    SyncWriteStream.prototype._write = function(chunk, encoding, cb) {
      try {
        writeSync(this.fd, chunk, 0, chunk.length);
      } catch (e) {
        cb(e);
        return;
      }
      cb();
    };

    SyncWriteStream.prototype._destroy = function(err, cb) {
      if (this.fd === null)
        return cb(err);

      if (this.autoClose)
        closeSync(this.fd);

      this.fd = null;
      cb(err);
    };

    SyncWriteStream.prototype.destroySoon =
      SyncWriteStream.prototype.destroy;

    module.exports = SyncWriteStream;
  },

  "internal/fs/cp/cp": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeEvery,
      ArrayPrototypeFilter,
      Boolean,
      ErrorCaptureStackTrace,
      Promise,
      PromisePrototypeThen,
      PromiseReject,
      SafePromiseAll,
      StringPrototypeSplit,
    } = primordials;
    const {
      codes: {
        ERR_FS_CP_DIR_TO_NON_DIR,
        ERR_FS_CP_EEXIST,
        ERR_FS_CP_EINVAL,
        ERR_FS_CP_FIFO_PIPE,
        ERR_FS_CP_NON_DIR_TO_DIR,
        ERR_FS_CP_SOCKET,
        ERR_FS_CP_SYMLINK_TO_SUBDIRECTORY,
        ERR_FS_CP_UNKNOWN,
        ERR_FS_EISDIR,
      },
    } = require('internal/errors');
    const {
      os: {
        errno: {
          EEXIST,
          EISDIR,
          EINVAL,
          ENOTDIR,
        },
      },
    } = internalBinding('constants');
    const {
      chmod,
      copyFile,
      lstat,
      mkdir,
      opendir,
      readlink,
      stat,
      symlink,
      unlink,
      utimes,
    } = require('fs/promises');
    const {
      dirname,
      isAbsolute,
      join,
      parse,
      resolve,
      sep,
    } = require('path');
    const fsBinding = internalBinding('fs');
    const permission = require('internal/process/permission');

    async function cpFn(src, dest, opts) {

      if (opts.preserveTimestamps && process.arch === 'ia32') {
        const warning = 'Using the preserveTimestamps option in 32-bit ' +
          'node is not recommended';
        process.emitWarning(warning, 'TimestampPrecisionWarning');
      }
      const stats = await checkPaths(src, dest, opts);
      const { srcStat, destStat, skipped } = stats;
      if (skipped) return;
      await checkParentPaths(src, srcStat, dest);
      return checkParentDir(destStat, src, dest, opts);
    }

    async function checkPaths(src, dest, opts) {
      if (opts.filter && !(await opts.filter(src, dest))) {
        return { __proto__: null, skipped: true };
      }
      const { 0: srcStat, 1: destStat } = await getStats(src, dest, opts);
      if (destStat) {
        if (areIdentical(srcStat, destStat)) {
          throw new ERR_FS_CP_EINVAL({
            message: 'src and dest cannot be the same',
            path: dest,
            syscall: 'cp',
            errno: EINVAL,
            code: 'EINVAL',
          });
        }
        if (srcStat.isDirectory() && !destStat.isDirectory()) {
          throw new ERR_FS_CP_DIR_TO_NON_DIR({
            message: `cannot overwrite non-directory ${dest} ` +
                `with directory ${src}`,
            path: dest,
            syscall: 'cp',
            errno: EISDIR,
            code: 'EISDIR',
          });
        }
        if (!srcStat.isDirectory() && destStat.isDirectory()) {
          throw new ERR_FS_CP_NON_DIR_TO_DIR({
            message: `cannot overwrite directory ${dest} ` +
                `with non-directory ${src}`,
            path: dest,
            syscall: 'cp',
            errno: ENOTDIR,
            code: 'ENOTDIR',
          });
        }
      }

      if (srcStat.isDirectory() && isSrcSubdir(src, dest)) {
        throw new ERR_FS_CP_EINVAL({
          message: `cannot copy ${src} to a subdirectory of self ${dest}`,
          path: dest,
          syscall: 'cp',
          errno: EINVAL,
          code: 'EINVAL',
        });
      }
      return { __proto__: null, srcStat, destStat, skipped: false };
    }

    function areIdentical(srcStat, destStat) {
      return destStat.ino && destStat.dev && destStat.ino === srcStat.ino &&
        destStat.dev === srcStat.dev;
    }

    function getStats(src, dest, opts) {
      const statFunc = opts.dereference ?
        (file) => stat(file, { bigint: true }) :
        (file) => lstat(file, { bigint: true });
      return SafePromiseAll([
        statFunc(src),
        PromisePrototypeThen(statFunc(dest), undefined, (err) => {
          if (err.code === 'ENOENT') return null;
          throw err;
        }),
      ]);
    }

    async function checkParentDir(destStat, src, dest, opts) {
      const destParent = dirname(dest);
      const dirExists = await pathExists(destParent);
      if (dirExists) return getStatsForCopy(destStat, src, dest, opts);
      await mkdir(destParent, { recursive: true });
      return getStatsForCopy(destStat, src, dest, opts);
    }

    function pathExists(dest) {
      return PromisePrototypeThen(
        stat(dest),
        () => true,
        (err) => (err.code === 'ENOENT' ? false : PromiseReject(err)));
    }

    async function checkParentPaths(src, srcStat, dest) {
      const srcParent = resolve(dirname(src));
      const destParent = resolve(dirname(dest));
      if (destParent === srcParent || destParent === parse(destParent).root) {
        return;
      }
      let destStat;
      try {
        destStat = await stat(destParent, { bigint: true });
      } catch (err) {
        if (err.code === 'ENOENT') return;
        throw err;
      }
      if (areIdentical(srcStat, destStat)) {
        throw new ERR_FS_CP_EINVAL({
          message: `cannot copy ${src} to a subdirectory of self ${dest}`,
          path: dest,
          syscall: 'cp',
          errno: EINVAL,
          code: 'EINVAL',
        });
      }
      return checkParentPaths(src, srcStat, destParent);
    }

    const normalizePathToArray = (path) =>
      ArrayPrototypeFilter(StringPrototypeSplit(resolve(path), sep), Boolean);

    function isSrcSubdir(src, dest) {
      const srcArr = normalizePathToArray(src);
      const destArr = normalizePathToArray(dest);
      return ArrayPrototypeEvery(srcArr, (cur, i) => destArr[i] === cur);
    }

    async function getStatsForCopy(destStat, src, dest, opts) {
      const statFn = opts.dereference ? stat : lstat;
      const srcStat = await statFn(src);
      if (srcStat.isDirectory() && opts.recursive) {
        return onDir(srcStat, destStat, src, dest, opts);
      } else if (srcStat.isDirectory()) {
        throw new ERR_FS_EISDIR({
          message: `${src} is a directory (not copied)`,
          path: src,
          syscall: 'cp',
          errno: EISDIR,
          code: 'EISDIR',
        });
      } else if (srcStat.isFile() ||
                srcStat.isCharacterDevice() ||
                srcStat.isBlockDevice()) {
        return onFile(srcStat, destStat, src, dest, opts);
      } else if (srcStat.isSymbolicLink()) {
        return onLink(destStat, src, dest, opts);
      }
      throw errorForSpecialFile(srcStat.isSocket() ? 'socket' : srcStat.isFIFO() ? 'fifo' : 'unknown', dest);
    }

    function errorForSpecialFile(kind, dest) {
      const info = { path: dest, syscall: 'cp', errno: EINVAL, code: 'EINVAL' };
      if (kind === 'socket') {
        return new ERR_FS_CP_SOCKET({ message: `cannot copy a socket file: ${dest}`, ...info });
      }
      if (kind === 'fifo') {
        return new ERR_FS_CP_FIFO_PIPE({ message: `cannot copy a FIFO pipe: ${dest}`, ...info });
      }
      return new ERR_FS_CP_UNKNOWN({ message: `cannot copy an unknown file type: ${dest}`, ...info });
    }

    function onFile(srcStat, destStat, src, dest, opts) {
      if (!destStat) return _copyFile(srcStat, src, dest, opts);
      return mayCopyFile(srcStat, src, dest, opts);
    }

    async function mayCopyFile(srcStat, src, dest, opts) {
      if (opts.force) {
        await unlink(dest);
        return _copyFile(srcStat, src, dest, opts);
      } else if (opts.errorOnExist) {
        throw new ERR_FS_CP_EEXIST({
          message: `${dest} already exists`,
          path: dest,
          syscall: 'cp',
          errno: EEXIST,
          code: 'EEXIST',
        });
      }
    }

    async function _copyFile(srcStat, src, dest, opts) {
      await copyFile(src, dest, opts.mode);
      if (opts.preserveTimestamps) {
        return handleTimestampsAndMode(srcStat.mode, src, dest);
      }
      return setDestMode(dest, srcStat.mode);
    }

    async function handleTimestampsAndMode(srcMode, src, dest) {

      if (fileIsNotWritable(srcMode)) {
        await makeFileWritable(dest, srcMode);
      }
      return setDestTimestampsAndMode(srcMode, src, dest);
    }

    function fileIsNotWritable(srcMode) {
      return (srcMode & 0o200) === 0;
    }

    function makeFileWritable(dest, srcMode) {
      return setDestMode(dest, srcMode | 0o200);
    }

    async function setDestTimestampsAndMode(srcMode, src, dest) {
      await setDestTimestamps(src, dest);
      return setDestMode(dest, srcMode);
    }

    function setDestMode(dest, srcMode) {
      return chmod(dest, srcMode);
    }

    async function setDestTimestamps(src, dest) {

      const updatedSrcStat = await stat(src);
      return utimes(dest, updatedSrcStat.atime, updatedSrcStat.mtime);
    }

    async function onDir(srcStat, destStat, src, dest, opts) {
      if (!destStat) return mkDirAndCopy(srcStat.mode, src, dest, opts);
      if (opts.errorOnExist && !opts.force) {
        throw new ERR_FS_CP_EEXIST({
          message: `${dest} already exists`,
          path: dest,
          syscall: 'cp',
          errno: EEXIST,
          code: 'EEXIST',
        });
      }
      await copyDir(src, dest, opts);
      if (opts.preserveTimestamps) {
        await setDestTimestamps(src, dest);
      }
    }

    async function mkDirAndCopy(srcMode, src, dest, opts) {

      if (!opts.filter && !opts.dereference && !permission.isEnabled()) {

        return copyDirNative(src, dest, opts);
      }
      await mkdir(dest);
      await copyDir(src, dest, opts);
      if (opts.preserveTimestamps) {
        await setDestTimestamps(src, dest);
      }
      return setDestMode(dest, srcMode);
    }

    function copyDirNative(src, dest, opts) {
      return new Promise((resolve, reject) => {
        const job = new fsBinding.CpDirJob(src, dest, opts.force, opts.dereference, opts.errorOnExist,
                                           opts.verbatimSymlinks, opts.preserveTimestamps, opts.mode);

        job.ondone = (err, specialFile, specialFilePath) => {
          if (specialFile !== undefined) {
            err = errorForSpecialFile(specialFile, specialFilePath);
          }
          if (err != null) {
            ErrorCaptureStackTrace(err, copyDirNative);
            reject(err);
          } else {
            resolve();
          }
        };
        job.run();
      });
    }

    async function copyDir(src, dest, opts) {
      const dir = await opendir(src);

      for await (const { name } of dir) {
        const srcItem = join(src, name);
        const destItem = join(dest, name);
        const { destStat, skipped } = await checkPaths(srcItem, destItem, opts);
        if (!skipped) await getStatsForCopy(destStat, srcItem, destItem, opts);
      }
    }

    async function onLink(destStat, src, dest, opts) {
      let resolvedSrc = await readlink(src);
      if (!opts.verbatimSymlinks && !isAbsolute(resolvedSrc)) {
        resolvedSrc = resolve(dirname(src), resolvedSrc);
      }
      const srcIsDir = fsBinding.internalModuleStat(src) === 1;
      const symlinkType = srcIsDir ? 'dir' : 'file';
      if (!destStat) {
        return symlink(resolvedSrc, dest, symlinkType);
      }
      let resolvedDest;
      try {
        resolvedDest = await readlink(dest);
      } catch (err) {

        if (err.code === 'EINVAL' || err.code === 'UNKNOWN') {
          return symlink(resolvedSrc, dest, symlinkType);
        }
        throw err;
      }
      if (!isAbsolute(resolvedDest)) {
        resolvedDest = resolve(dirname(dest), resolvedDest);
      }

      if (srcIsDir && isSrcSubdir(resolvedSrc, resolvedDest)) {
        throw new ERR_FS_CP_EINVAL({
          message: `cannot copy ${resolvedSrc} to a subdirectory of self ` +
                `${resolvedDest}`,
          path: dest,
          syscall: 'cp',
          errno: EINVAL,
          code: 'EINVAL',
        });
      }

      const srcStat = await stat(src);
      if (srcStat.isDirectory() && isSrcSubdir(resolvedDest, resolvedSrc)) {
        throw new ERR_FS_CP_SYMLINK_TO_SUBDIRECTORY({
          message: `cannot overwrite ${resolvedDest} with ${resolvedSrc}`,
          path: dest,
          syscall: 'cp',
          errno: EINVAL,
          code: 'EINVAL',
        });
      }
      return copyLink(resolvedSrc, dest, symlinkType);
    }

    async function copyLink(resolvedSrc, dest, symlinkType) {
      await unlink(dest);
      return symlink(resolvedSrc, dest, symlinkType);
    }

    module.exports = {
      areIdentical,
      cpFn,
      isSrcSubdir,
    };
  },

  "internal/fs/cp/cp-sync": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const fsBinding = internalBinding('fs');
    const { isSrcSubdir } = require('internal/fs/cp/cp');
    const { codes: {
      ERR_FS_CP_EEXIST,
      ERR_FS_CP_EINVAL,
      ERR_FS_CP_SYMLINK_TO_SUBDIRECTORY,
      ERR_INVALID_RETURN_VALUE,
    } } = require('internal/errors');
    const {
      os: {
        errno: {
          EEXIST,
          EINVAL,
        },
      },
    } = internalBinding('constants');
    const {
      chmodSync,
      copyFileSync,
      lstatSync,
      mkdirSync,
      opendirSync,
      readlinkSync,
      statSync,
      symlinkSync,
      unlinkSync,
      utimesSync,
    } = require('fs');
    const {
      dirname,
      isAbsolute,
      join,
      resolve,
    } = require('path');
    const { isPromise } = require('util/types');

    function cpSyncFn(src, dest, opts) {

      if (opts.preserveTimestamps && process.arch === 'ia32') {
        const warning = 'Using the preserveTimestamps option in 32-bit ' +
          'node is not recommended';
        process.emitWarning(warning, 'TimestampPrecisionWarning');
      }
      if (opts.filter) {
        const shouldCopy = opts.filter(src, dest);
        if (isPromise(shouldCopy)) {
          throw new ERR_INVALID_RETURN_VALUE('boolean', 'filter', shouldCopy);
        }
        if (!shouldCopy) return;
      }

      fsBinding.cpSyncCheckPaths(src, dest, opts.dereference, opts.recursive);

      return getStats(src, dest, opts);
    }

    function getStats(src, dest, opts) {

      const statSyncFn = opts.dereference ? statSync : lstatSync;
      const srcStat = statSyncFn(src);
      const destStat = statSyncFn(dest, { bigint: true, throwIfNoEntry: false });

      if (srcStat.isDirectory() && opts.recursive) {
        return onDir(srcStat, destStat, src, dest, opts);
      } else if (srcStat.isFile() ||
               srcStat.isCharacterDevice() ||
               srcStat.isBlockDevice()) {
        return onFile(srcStat, destStat, src, dest, opts);
      } else if (srcStat.isSymbolicLink()) {
        return onLink(destStat, src, dest, opts.verbatimSymlinks);
      }

      const assert = require('internal/assert');
      assert.fail('Unreachable code');
    }

    function onFile(srcStat, destStat, src, dest, opts) {
      if (!destStat) return copyFile(srcStat, src, dest, opts);

      if (opts.force) {
        return fsBinding.cpSyncOverrideFile(src, dest, opts.mode, opts.preserveTimestamps);
      }

      if (opts.errorOnExist) {
        throw new ERR_FS_CP_EEXIST({
          message: `${dest} already exists`,
          path: dest,
          syscall: 'cp',
          errno: EEXIST,
          code: 'EEXIST',
        });
      }
    }

    function copyFile(srcStat, src, dest, opts) {
      copyFileSync(src, dest, opts.mode);
      if (opts.preserveTimestamps) handleTimestamps(srcStat.mode, src, dest);
      return setDestMode(dest, srcStat.mode);
    }

    function handleTimestamps(srcMode, src, dest) {

      if (fileIsNotWritable(srcMode)) makeFileWritable(dest, srcMode);
      return setDestTimestamps(src, dest);
    }

    function fileIsNotWritable(srcMode) {
      return (srcMode & 0o200) === 0;
    }

    function makeFileWritable(dest, srcMode) {
      return setDestMode(dest, srcMode | 0o200);
    }

    function setDestMode(dest, srcMode) {
      return chmodSync(dest, srcMode);
    }

    function setDestTimestamps(src, dest) {

      const updatedSrcStat = statSync(src);
      return utimesSync(dest, updatedSrcStat.atime, updatedSrcStat.mtime);
    }

    function onDir(srcStat, destStat, src, dest, opts) {
      if (!destStat) return copyDir(src, dest, opts, true, srcStat.mode);
      if (opts.errorOnExist && !opts.force) {
        throw new ERR_FS_CP_EEXIST({
          message: `${dest} already exists`,
          path: dest,
          syscall: 'cp',
          errno: EEXIST,
          code: 'EEXIST',
        });
      }
      return copyDir(src, dest, opts);
    }

    function copyDir(src, dest, opts, mkDir, srcMode) {
      if (!opts.filter) {

        return fsBinding.cpSyncCopyDir(src, dest,
                                       opts.force,
                                       opts.dereference,
                                       opts.errorOnExist,
                                       opts.verbatimSymlinks,
                                       opts.preserveTimestamps);
      }

      if (mkDir) {
        mkdirSync(dest);
      }

      const dir = opendirSync(src);

      try {
        let dirent;

        while ((dirent = dir.readSync()) !== null) {
          const { name } = dirent;
          const srcItem = join(src, name);
          const destItem = join(dest, name);
          let shouldCopy = true;

          if (opts.filter) {
            shouldCopy = opts.filter(srcItem, destItem);
            if (isPromise(shouldCopy)) {
              throw new ERR_INVALID_RETURN_VALUE('boolean', 'filter', shouldCopy);
            }
          }

          if (shouldCopy) {
            getStats(srcItem, destItem, opts);
          }
        }
      } finally {
        dir.closeSync();

        if (opts.preserveTimestamps) {
          setDestTimestamps(src, dest);
        }
        if (srcMode !== undefined) {
          setDestMode(dest, srcMode);
        }
      }
    }

    function onLink(destStat, src, dest, verbatimSymlinks) {
      let resolvedSrc = readlinkSync(src);
      if (!verbatimSymlinks && !isAbsolute(resolvedSrc)) {
        resolvedSrc = resolve(dirname(src), resolvedSrc);
      }
      const srcIsDir = fsBinding.internalModuleStat(src) === 1;
      const symlinkType = srcIsDir ? 'dir' : 'file';
      if (!destStat) {
        return symlinkSync(resolvedSrc, dest, symlinkType);
      }
      let resolvedDest;
      try {
        resolvedDest = readlinkSync(dest);
      } catch (err) {

        if (err.code === 'EINVAL' || err.code === 'UNKNOWN') {
          return symlinkSync(resolvedSrc, dest, symlinkType);
        }
        throw err;
      }
      if (!isAbsolute(resolvedDest)) {
        resolvedDest = resolve(dirname(dest), resolvedDest);
      }

      if (srcIsDir && isSrcSubdir(resolvedSrc, resolvedDest)) {
        throw new ERR_FS_CP_EINVAL({
          message: `cannot copy ${resolvedSrc} to a subdirectory of self ` +
              `${resolvedDest}`,
          path: dest,
          syscall: 'cp',
          errno: EINVAL,
          code: 'EINVAL',
        });
      }

      if (statSync(dest).isDirectory() && isSrcSubdir(resolvedDest, resolvedSrc)) {
        throw new ERR_FS_CP_SYMLINK_TO_SUBDIRECTORY({
          message: `cannot overwrite ${resolvedDest} with ${resolvedSrc}`,
          path: dest,
          syscall: 'cp',
          errno: EINVAL,
          code: 'EINVAL',
        });
      }
      return copyLink(resolvedSrc, dest, symlinkType);
    }

    function copyLink(resolvedSrc, dest, symlinkType) {
      unlinkSync(dest);
      return symlinkSync(resolvedSrc, dest, symlinkType);
    }

    module.exports = { cpSyncFn };
  },

  "internal/fs/watchers": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      ArrayPrototypePush,
      ArrayPrototypeShift,
      Error,
      FunctionPrototypeCall,
      ObjectDefineProperty,
      ObjectSetPrototypeOf,
      PromiseWithResolvers,
      RegExpPrototypeExec,
      Symbol,
    } = primordials;

    const {
      AbortError,
      UVException,
      codes: {
        ERR_FS_WATCH_QUEUE_OVERFLOW,
        ERR_INVALID_ARG_VALUE,
      },
    } = require('internal/errors');

    const {
      kEmptyObject,
      getLazy,
      isWindows,
      isMacOS,
    } = require('internal/util');

    const {
      kFsStatsFieldsNumber,
      StatWatcher: _StatWatcher,
    } = internalBinding('fs');

    const { FSEvent } = internalBinding('fs_event_wrap');
    const { UV_ENOSPC, UV_ENOENT } = internalBinding('uv');
    const { EventEmitter } = require('events');

    const {
      getStatsFromBinding,
      getValidatedPath,
    } = require('internal/fs/utils');

    const {
      defaultTriggerAsyncIdScope,
      symbols: { owner_symbol },
    } = require('internal/async_hooks');

    const { toNamespacedPath } = require('path');

    const {
      validateAbortSignal,
      validateBoolean,
      validateIgnoreOption,
      validateObject,
      validateUint32,
      validateInteger,
      validateOneOf,
    } = require('internal/validators');

    const {
      Buffer: {
        isEncoding,
      },
    } = require('buffer');

    const { isRegExp } = require('internal/util/types');

    const assert = require('internal/assert');

    const kOldStatus = Symbol('kOldStatus');
    const kUseBigint = Symbol('kUseBigint');

    const kFSWatchStart = Symbol('kFSWatchStart');
    const kFSStatWatcherStart = Symbol('kFSStatWatcherStart');
    const KFSStatWatcherRefCount = Symbol('KFSStatWatcherRefCount');
    const KFSStatWatcherMaxRefCount = Symbol('KFSStatWatcherMaxRefCount');
    const kFSStatWatcherAddOrCleanRef = Symbol('kFSStatWatcherAddOrCleanRef');

    const lazyMinimatch = getLazy(() => require('internal/deps/minimatch/index'));

    function createIgnoreMatcher(ignore) {
      if (ignore == null) return null;
      const matchers = ArrayIsArray(ignore) ? ignore : [ignore];
      const compiled = [];

      for (let i = 0; i < matchers.length; i++) {
        const matcher = matchers[i];
        if (typeof matcher === 'string') {
          const mm = new (lazyMinimatch().Minimatch)(matcher, {
            __proto__: null,
            nocase: isWindows || isMacOS,
            windowsPathsNoEscape: true,
            nonegate: true,
            nocomment: true,
            optimizationLevel: 2,
            platform: process.platform,

            matchBase: true,
          });
          ArrayPrototypePush(compiled, (filename) => mm.match(filename));
        } else if (isRegExp(matcher)) {
          ArrayPrototypePush(compiled, (filename) => RegExpPrototypeExec(matcher, filename) !== null);
        } else {

          ArrayPrototypePush(compiled, matcher);
        }
      }

      return (filename) => {
        for (let i = 0; i < compiled.length; i++) {
          if (compiled[i](filename)) return true;
        }
        return false;
      };
    }

    function emitStop(self) {
      self.emit('stop');
    }

    function StatWatcher(bigint) {
      FunctionPrototypeCall(EventEmitter, this);

      this._handle = null;
      this[kOldStatus] = -1;
      this[kUseBigint] = bigint;
      this[KFSStatWatcherRefCount] = 1;
      this[KFSStatWatcherMaxRefCount] = 1;
    }
    ObjectSetPrototypeOf(StatWatcher.prototype, EventEmitter.prototype);
    ObjectSetPrototypeOf(StatWatcher, EventEmitter);

    function onchange(newStatus, stats) {
      const self = this[owner_symbol];
      if (self[kOldStatus] === -1 &&
          newStatus === -1 &&
          stats[2] === stats[16]) {
        return;
      }

      self[kOldStatus] = newStatus;
      self.emit('change', getStatsFromBinding(stats),
                getStatsFromBinding(stats, kFsStatsFieldsNumber));
    }

    StatWatcher.prototype[kFSStatWatcherStart] = function(filename,
                                                          persistent,
                                                          interval) {
      if (this._handle !== null)
        return;

      this._handle = new _StatWatcher(this[kUseBigint]);
      this._handle[owner_symbol] = this;
      this._handle.onchange = onchange;
      if (!persistent)
        this.unref();

      this[kOldStatus] = -1;

      filename = getValidatedPath(filename, 'filename');
      validateUint32(interval, 'interval');

      interval += 0;
      const err = this._handle.start(toNamespacedPath(filename), interval);
      if (err) {
        const error = new UVException({
          errno: err,
          syscall: 'watch',
          path: filename,
        });
        error.filename = filename;
        throw error;
      }
    };

    StatWatcher.prototype.start = () => {};

    StatWatcher.prototype.stop = function() {
      if (this._handle === null)
        return;

      defaultTriggerAsyncIdScope(this._handle.getAsyncId(),
                                 process.nextTick,
                                 emitStop,
                                 this);
      this._handle.close();
      this._handle = null;
    };

    StatWatcher.prototype[kFSStatWatcherAddOrCleanRef] = function(operate) {
      if (operate === 'add') {

        this[KFSStatWatcherRefCount]++;
        this[KFSStatWatcherMaxRefCount]++;
      } else if (operate === 'clean') {

        this[KFSStatWatcherMaxRefCount]--;
        this.unref();
      } else if (operate === 'cleanAll') {

        this[KFSStatWatcherMaxRefCount] = 0;
        this[KFSStatWatcherRefCount] = 0;
        this._handle?.unref();
      }
    };

    StatWatcher.prototype.ref = function() {

      if (this[KFSStatWatcherRefCount] === this[KFSStatWatcherMaxRefCount])
        return this;
      if (this._handle && this[KFSStatWatcherRefCount]++ === 0)
        this._handle.ref();
      return this;
    };

    StatWatcher.prototype.unref = function() {

      if (this[KFSStatWatcherRefCount] === 0) return this;
      if (this._handle && --this[KFSStatWatcherRefCount] === 0)
        this._handle.unref();
      return this;
    };

    function FSWatcher() {
      FunctionPrototypeCall(EventEmitter, this);

      this._handle = new FSEvent();
      this._handle[owner_symbol] = this;
      this._ignoreMatcher = null;

      this._handle.onchange = (status, eventType, filename) => {

        if (status < 0) {
          if (this._handle !== null) {

            this._handle.close();
            this._handle = null;
          }
          const error = new UVException({
            errno: status,
            syscall: 'watch',
            path: filename,
          });
          error.filename = filename;
          this.emit('error', error);
        } else {

          if (filename != null && this._ignoreMatcher?.(filename)) {
            return;
          }
          this.emit('change', eventType, filename);
        }
      };
    }
    ObjectSetPrototypeOf(FSWatcher.prototype, EventEmitter.prototype);
    ObjectSetPrototypeOf(FSWatcher, EventEmitter);

    FSWatcher.prototype[kFSWatchStart] = function(filename,
                                                  persistent,
                                                  recursive,
                                                  encoding,
                                                  ignore,
                                                  throwIfNoEntry = true) {
      if (this._handle === null) {
        return;
      }
      assert(this._handle instanceof FSEvent, 'handle must be a FSEvent');
      if (this._handle.initialized) {
        return;
      }

      filename = getValidatedPath(filename, 'filename');

      validateIgnoreOption(ignore, 'options.ignore');
      this._ignoreMatcher = createIgnoreMatcher(ignore);

      const err = this._handle.start(toNamespacedPath(filename),
                                     persistent,
                                     recursive,
                                     encoding);
      if (err) {
        if (!throwIfNoEntry && err === UV_ENOENT) {
          return;
        }

        const error = new UVException({
          errno: err,
          syscall: 'watch',
          path: filename,
          message: err === UV_ENOSPC ?
            'System limit for number of file watchers reached' : '',
        });
        error.filename = filename;
        throw error;
      }
    };

    FSWatcher.prototype.start = () => {};

    FSWatcher.prototype.close = function() {
      if (this._handle === null) {
        return;
      }
      assert(this._handle instanceof FSEvent, 'handle must be a FSEvent');
      if (!this._handle.initialized) {
        return;
      }
      this._handle.close();
      this._handle = null;
      process.nextTick(emitCloseNT, this);
    };

    FSWatcher.prototype.ref = function() {
      if (this._handle) this._handle.ref();
      return this;
    };

    FSWatcher.prototype.unref = function() {
      if (this._handle) this._handle.unref();
      return this;
    };

    function emitCloseNT(self) {
      self.emit('close');
    }

    ObjectDefineProperty(FSEvent.prototype, 'owner', {
      __proto__: null,
      get() { return this[owner_symbol]; },
      set(v) { return this[owner_symbol] = v; },
    });

    let kResistStopPropagation;

    async function* watch(filename, options = kEmptyObject) {
      const path = toNamespacedPath(getValidatedPath(filename));
      validateObject(options, 'options');

      const {
        persistent = true,
        recursive = false,
        encoding = 'utf8',
        maxQueue = 2048,
        overflow = 'ignore',
        signal,
        ignore,
      } = options;

      validateBoolean(persistent, 'options.persistent');
      validateBoolean(recursive, 'options.recursive');
      validateInteger(maxQueue, 'options.maxQueue');
      validateOneOf(overflow, 'options.overflow', ['ignore', 'error']);
      validateAbortSignal(signal, 'options.signal');
      validateIgnoreOption(ignore, 'options.ignore');

      if (encoding && !isEncoding(encoding)) {
        const reason = 'is invalid encoding';
        throw new ERR_INVALID_ARG_VALUE('encoding', encoding, reason);
      }

      if (signal?.aborted)
        throw new AbortError(undefined, { cause: signal.reason });

      const handle = new FSEvent();
      const ignoreMatcher = createIgnoreMatcher(ignore);
      let { promise, resolve } = PromiseWithResolvers();
      const queue = [];
      const oncancel = () => {
        handle.close();
        resolve();
      };

      try {
        if (signal) {
          kResistStopPropagation ??= require('internal/event_target').kResistStopPropagation;
          signal.addEventListener('abort', oncancel, { __proto__: null, once: true, [kResistStopPropagation]: true });
        }
        handle.onchange = (status, eventType, filename) => {
          if (status < 0) {
            const error = new UVException({
              errno: status,
              syscall: 'watch',
              path: filename,
            });
            error.filename = filename;
            handle.close();
            ArrayPrototypePush(queue, error);
            resolve();
            return;
          }

          if (filename != null && ignoreMatcher?.(filename)) {
            return;
          }
          if (queue.length < maxQueue) {
            ArrayPrototypePush(queue, { __proto__: null, eventType, filename });
            resolve();
          } else if (overflow === 'error') {
            queue.length = 0;
            ArrayPrototypePush(queue, new ERR_FS_WATCH_QUEUE_OVERFLOW(maxQueue));
            resolve();
          } else {
            process.emitWarning('fs.watch maxQueue exceeded');
          }
        };

        const err = handle.start(path, persistent, recursive, encoding);
        if (err) {
          const error = new UVException({
            errno: err,
            syscall: 'watch',
            path: filename,
            message: err === UV_ENOSPC ?
              'System limit for number of file watchers reached' : '',
          });
          error.filename = filename;
          handle.close();
          throw error;
        }

        while (!signal?.aborted) {
          await promise;
          while (queue.length) {
            const item = ArrayPrototypeShift(queue);
            if (item instanceof Error) {
              throw item;
            } else {
              yield item;
            }
          }
          ({ promise, resolve } = PromiseWithResolvers());
        }
        if (signal?.aborted) {
          throw new AbortError(undefined, { cause: signal?.reason });
        }
      } finally {
        handle.close();
        signal?.removeEventListener('abort', oncancel);
      }
    }

    module.exports = {
      createIgnoreMatcher,
      FSWatcher,
      StatWatcher,
      kFSWatchStart,
      kFSStatWatcherStart,
      kFSStatWatcherAddOrCleanRef,
      watch,
    };
  },

  "internal/fs/recursive_watch": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Promise,
      SafeMap,
      SafeSet,
      StringPrototypeStartsWith,
      SymbolAsyncIterator,
    } = primordials;

    const { EventEmitter } = require('events');
    const assert = require('internal/assert');
    const {
      AbortError,
      codes: {
        ERR_INVALID_ARG_VALUE,
      },
    } = require('internal/errors');
    const { getValidatedPath } = require('internal/fs/utils');
    const { createIgnoreMatcher, kFSWatchStart } = require('internal/fs/watchers');
    const { kEmptyObject } = require('internal/util');
    const { validateBoolean, validateAbortSignal, validateIgnoreOption } = require('internal/validators');
    const {
      basename: pathBasename,
      join: pathJoin,
      relative: pathRelative,
      resolve: pathResolve,
      sep: pathSep,
    } = require('path');

    let internalSync;

    function lazyLoadFsSync() {
      internalSync ??= require('fs');
      return internalSync;
    }

    let kResistStopPropagation;

    const kIsAIX = process.platform === 'aix';

    function isPathMissingForWatch(error, file) {
      if (error.code === 'ENOENT') {
        return true;
      }

      if (!kIsAIX || error.code !== 'ENODEV') {
        return false;
      }
      try {
        return lazyLoadFsSync().statSync(file, { throwIfNoEntry: false }) === undefined;
      } catch {
        return false;
      }
    }

    const kDirectoryWatchReportsEntries = process.platform === 'linux';

    class FSWatcher extends EventEmitter {
      #options = null;
      #closed = false;

      #entries = new SafeSet();

      #watchers = new SafeMap();
      #symbolicLinks = new SafeSet();
      #rootPath = pathResolve();
      #ignoreMatcher = null;

      constructor(options = kEmptyObject) {
        super();

        assert(typeof options === 'object');

        const { persistent, recursive, signal, encoding, ignore } = options;
        let { throwIfNoEntry } = options;

        if (recursive != null) {
          validateBoolean(recursive, 'options.recursive');
        }

        if (persistent != null) {
          validateBoolean(persistent, 'options.persistent');
        }

        if (signal != null) {
          validateAbortSignal(signal, 'options.signal');
        }

        if (throwIfNoEntry != null) {
          validateBoolean(throwIfNoEntry, 'options.throwIfNoEntry');
        } else {
          throwIfNoEntry = true;
        }

        if (encoding != null) {

          if (typeof encoding !== 'string') {
            throw new ERR_INVALID_ARG_VALUE('options.encoding', encoding);
          }
        }

        validateIgnoreOption(ignore, 'options.ignore');
        this.#ignoreMatcher = createIgnoreMatcher(ignore);

        this.#options = { persistent, recursive, signal, encoding, throwIfNoEntry };
      }

      close() {
        if (this.#closed) {
          return;
        }

        this.#closed = true;

        for (const watcher of this.#watchers.values()) {
          watcher.close();
        }
        this.#watchers.clear();
        this.#entries.clear();
        this.#symbolicLinks.clear();
        this.emit('close');
      }

      #emit(eventType, file) {
        this.emit('change', eventType, pathRelative(this.#rootPath, file));
      }

      #forget(file) {
        const watcher = this.#watchers.get(file);
        if (watcher !== undefined) {
          watcher.close();
          this.#watchers.delete(file);
        }
        this.#entries.delete(file);
        this.#symbolicLinks.delete(file);

        const childPrefix = file + pathSep;
        for (const entry of this.#entries) {
          if (StringPrototypeStartsWith(entry, childPrefix)) {
            this.#entries.delete(entry);
            this.#symbolicLinks.delete(entry);
            const childWatcher = this.#watchers.get(entry);
            if (childWatcher !== undefined) {
              childWatcher.close();
              this.#watchers.delete(entry);
            }
          }
        }
      }

      #watch(file, onChange) {
        if (this.#closed) {
          return false;
        }
        if (this.#watchers.has(file)) {
          return true;
        }
        const { watch } = lazyLoadFsSync();
        let watcher;
        try {
          watcher = watch(file, { persistent: this.#options.persistent }, onChange);
        } catch (err) {
          if (isPathMissingForWatch(err, file) &&
              (file !== this.#rootPath || !this.#options.throwIfNoEntry)) {
            return false;
          }
          throw err;
        }
        this.#watchers.set(file, watcher);
        return true;
      }

      #scanFolder(folder, initial) {
        if (!this.#watch(folder, (eventType, filename) => this.#onFolderEvent(folder, filename))) {
          this.#forget(folder);
          return;
        }

        const { readdirSync } = lazyLoadFsSync();
        let entries;
        try {
          entries = readdirSync(folder, { withFileTypes: true });
        } catch (error) {
          if (error.code === 'ENOENT' || error.code === 'ENOTDIR') {
            if (folder === this.#rootPath && initial &&
                (error.code !== 'ENOENT' || this.#options.throwIfNoEntry)) {
              throw error;
            }
            if (!initial && !this.#closed) {
              this.#emit('rename', folder);
            }
            this.#forget(folder);
          } else {
            this.emit('error', error);
          }
          return;
        }

        for (const entry of entries) {
          if (this.#closed) {
            break;
          }
          const file = pathJoin(folder, entry.name);
          if (!this.#entries.has(file) && !this.#ignoreMatcher?.(pathRelative(this.#rootPath, file))) {
            this.#addEntry(file, entry, initial);
          }
        }
      }

      #addEntry(file, entry, initial) {
        this.#entries.add(file);
        if (!initial) {
          this.#emit('rename', file);
        }
        if (entry.isSymbolicLink()) {

          this.#symbolicLinks.add(file);
          if (!this.#watch(file, () => this.#emit('rename', file))) {
            this.#forget(file);
          }
        } else if (entry.isDirectory()) {
          this.#scanFolder(file, initial);
        } else if (!kDirectoryWatchReportsEntries) {
          if (!this.#watch(file, () => this.#onEntryEvent(file))) {
            this.#forget(file);
          }
        }
      }

      #onFolderEvent(folder, filename) {
        if (this.#closed) {
          return;
        }
        const { lstatSync, statSync } = lazyLoadFsSync();
        if (!kDirectoryWatchReportsEntries || filename == null) {

          if (statSync(folder, { throwIfNoEntry: false }) === undefined) {
            this.#emit('rename', folder);
            this.#forget(folder);
          } else {
            this.#scanFolder(folder, false);
          }
          return;
        }

        const file = pathJoin(folder, filename);

        if (!this.#entries.has(file)) {
          if (this.#ignoreMatcher?.(pathRelative(this.#rootPath, file))) {
            return;
          }
          const entry = lstatSync(file, { throwIfNoEntry: false });
          if (entry !== undefined) {
            this.#addEntry(file, entry, false);
          } else if (folder === this.#rootPath && statSync(folder, { throwIfNoEntry: false }) === undefined) {
            this.#emit('rename', folder);
            this.#forget(folder);
          }
          return;
        }

        this.#onEntryEvent(file);
      }

      #onEntryEvent(file) {
        if (this.#closed) {
          return;
        }
        const { statSync } = lazyLoadFsSync();
        const stats = statSync(file, { throwIfNoEntry: false });
        if (stats === undefined) {
          this.#emit('rename', file);
          this.#forget(file);
        } else if (this.#symbolicLinks.has(file)) {
          this.#emit('rename', file);
        } else if (stats.isDirectory()) {
          this.#scanFolder(file, false);
        } else {
          this.#emit('change', file);
        }
      }

      #watchRootFile(file) {
        const { statSync } = lazyLoadFsSync();
        this.#entries.add(file);
        if (!this.#watch(file, () => {
          if (this.#closed) {
            return;
          }
          if (statSync(file, { throwIfNoEntry: false }) === undefined) {
            this.#emit('rename', file);
            this.#forget(file);
          } else {
            this.emit('change', 'change', pathBasename(file));
          }
        })) {
          this.#forget(file);
        }
      }

      [kFSWatchStart](filename) {
        filename = pathResolve(getValidatedPath(filename));

        try {
          const file = lazyLoadFsSync().statSync(filename);

          this.#rootPath = filename;
          this.#closed = false;

          if (file.isDirectory()) {
            this.#scanFolder(filename, true);
          } else {
            this.#watchRootFile(filename);
          }
        } catch (error) {
          if (this.#options.throwIfNoEntry || error.code !== 'ENOENT') {
            error.filename = filename;
            this.close();
            throw error;
          }
        }

      }

      ref() {
        for (const watcher of this.#watchers.values()) {
          watcher.ref();
        }
      }

      unref() {
        for (const watcher of this.#watchers.values()) {
          watcher.unref();
        }
      }

      [SymbolAsyncIterator]() {
        const { signal } = this.#options;
        const promiseExecutor = signal == null ?
          (resolve) => {
            this.once('change', (eventType, filename) => {
              resolve({ __proto__: null, value: { eventType, filename } });
            });
          } : (resolve, reject) => {
            const onAbort = () => {
              this.close();
              reject(new AbortError(undefined, { cause: signal.reason }));
            };
            if (signal.aborted) return onAbort();
            kResistStopPropagation ??= require('internal/event_target').kResistStopPropagation;
            signal.addEventListener('abort', onAbort, { __proto__: null, once: true, [kResistStopPropagation]: true });
            this.once('change', (eventType, filename) => {
              signal.removeEventListener('abort', onAbort);
              resolve({ __proto__: null, value: { eventType, filename } });
            });
          };
        return {
          next: () => (this.#closed ?
            { __proto__: null, done: true } :
            new Promise(promiseExecutor)),
          return: () => {
            this.close();
            return { __proto__: null, done: true };
          },
          [SymbolAsyncIterator]() { return this; },
        };
      }
    }

    module.exports = {
      FSWatcher,
      kFSWatchStart,
    };
  },

  "internal/fs/glob": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayFrom,
      ArrayIsArray,
      ArrayPrototypeAt,
      ArrayPrototypeFlatMap,
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      ArrayPrototypePop,
      ArrayPrototypePush,
      ArrayPrototypeSome,
      Promise,
      PromisePrototypeThen,
      SafeMap,
      SafeSet,
      StringPrototypeEndsWith,
      StringPrototypeSlice,
      StringPrototypeSplit,
      StringPrototypeStartsWith,
      StringPrototypeToLowerCase,
    } = primordials;

    const {
      lstatSync,
      readdirSync,
      realpathSync,
      statSync,
    } = require('fs');
    const realpathSyncNative = realpathSync.native;
    const {
      lstat,
      readdir,
      realpath,
      stat,
    } = require('fs/promises');
    const { join, resolve, relative, basename, isAbsolute, dirname, parse, sep } = require('path');

    const {
      kEmptyObject,
      isWindows,
      isMacOS,
    } = require('internal/util');
    const {
      validateBoolean,
      validateInteger,
      validateObject,
      validateString,
      validateStringArray,
    } = require('internal/validators');
    const { DirentFromStats } = require('internal/fs/utils');
    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
      },
      hideStackFrames,
    } = require('internal/errors');
    const assert = require('internal/assert');
    const { toPathIfFileURL } = require('internal/url');

    let minimatch;
    function lazyMinimatch() {
      minimatch ??= require('internal/deps/minimatch/index');
      return minimatch;
    }

    async function getDirent(path) {
      let stat;
      try {
        stat = await lstat(path);
      } catch {
        return null;
      }
      return new DirentFromStats(basename(path), stat, dirname(path));
    }

    function getDirentSync(path) {
      let stat;
      try {
        stat = lstatSync(path);
      } catch {
        return null;
      }
      return new DirentFromStats(basename(path), stat, dirname(path));
    }

    const validateStringArrayOrFunction = hideStackFrames((value, name) => {
      if (ArrayIsArray(value)) {
        for (let i = 0; i < value.length; ++i) {
          if (typeof value[i] !== 'string') {
            throw new ERR_INVALID_ARG_TYPE(`${name}[${i}]`, 'string', value[i]);
          }
        }
        return;
      }
      if (typeof value !== 'function') {
        throw new ERR_INVALID_ARG_TYPE(name, ['string[]', 'function'], value);
      }
    });

    function createMatcher(pattern, options = kEmptyObject) {
      const opts = {
        __proto__: null,
        nocase: isWindows || isMacOS,
        windowsPathsNoEscape: true,
        nonegate: true,
        nocomment: true,
        optimizationLevel: 2,
        platform: process.platform,
        nocaseMagicOnly: true,
        ...options,
      };
      return new (lazyMinimatch().Minimatch)(pattern, opts);
    }

    function cloneSet(values) {
      const cloned = new SafeSet();
      for (const value of values) {
        cloned.add(value);
      }
      return cloned;
    }

    function isOutsidePath(path) {
      return isAbsolute(path) ||
        path === '..' ||
        StringPrototypeStartsWith(path, `..${sep}`);
    }

    function isStrictDescendant(path) {
      return path !== '' && !isOutsidePath(path);
    }

    function pathDepth(path) {
      if (path === '') {
        return 0;
      }
      if (isAbsolute(path)) {
        return Infinity;
      }
      return StringPrototypeSplit(path, sep).length;
    }

    function ancestorAtDepth(path, relativePath) {
      let ancestor = path;
      if (relativePath !== '') {
        const depth = pathDepth(relativePath);
        for (let i = 0; i < depth; i++) {
          ancestor = dirname(ancestor);
        }
      }
      return ancestor;
    }

    function caseSensitiveRelative(path, otherPath) {
      const pathRoot = parse(path).root;
      const otherPathRoot = parse(otherPath).root;
      if (StringPrototypeToLowerCase(pathRoot) !==
          StringPrototypeToLowerCase(otherPathRoot)) {
        return otherPath;
      }
      const pathTail = StringPrototypeSlice(path, pathRoot.length);
      const otherPathTail = StringPrototypeSlice(otherPath, otherPathRoot.length);
      const pathParts = pathTail === '' ? [] : StringPrototypeSplit(pathTail, sep);
      const otherPathParts = otherPathTail === '' ?
        [] : StringPrototypeSplit(otherPathTail, sep);
      let common = 0;
      while (common < pathParts.length &&
             common < otherPathParts.length &&
             pathParts[common] === otherPathParts[common]) {
        common++;
      }
      const parts = [];
      for (let i = common; i < pathParts.length; i++) {
        ArrayPrototypePush(parts, '..');
      }
      for (let i = common; i < otherPathParts.length; i++) {
        ArrayPrototypePush(parts, otherPathParts[i]);
      }
      return ArrayPrototypeJoin(parts, sep);
    }

    class Cache {
      #cache = new SafeMap();
      #statsCache = new SafeMap();
      #followStatsCache = new SafeMap();
      #identityCache = new SafeMap();
      #identityRealpathCache = new SafeMap();
      #readdirCache = new SafeMap();
      #realpathCache = new SafeMap();

      stat(path) {
        const cached = this.#statsCache.get(path);
        if (cached) {
          return cached;
        }
        const promise = getDirent(path);
        this.#statsCache.set(path, promise);
        return promise;
      }
      statSync(path) {
        const cached = this.#statsCache.get(path);

        if (cached && !(cached instanceof Promise)) {
          return cached;
        }
        const val = getDirentSync(path);
        this.#statsCache.set(path, val);
        return val;
      }
      followStat(path) {
        const cached = this.#followStatsCache.get(path);
        if (cached) {
          return cached;
        }
        const promise = PromisePrototypeThen(stat(path), null, () => null);
        this.#followStatsCache.set(path, promise);
        return promise;
      }
      followStatSync(path) {
        const cached = this.#followStatsCache.get(path);
        if (cached && !(cached instanceof Promise)) {
          return cached;
        }
        let val;
        try {
          val = statSync(path);
        } catch {
          val = null;
        }
        this.#followStatsCache.set(path, val);
        return val;
      }
      identity(path) {
        const cached = this.#identityCache.get(path);
        if (cached) {
          return cached;
        }
        const promise = PromisePrototypeThen(
          lstat(path),
          ({ dev, ino }) => `${dev}:${ino}`,
          () => null,
        );
        this.#identityCache.set(path, promise);
        return promise;
      }
      identitySync(path) {
        const cached = this.#identityCache.get(path);
        if (cached && !(cached instanceof Promise)) {
          return cached;
        }
        let val;
        try {
          const { dev, ino } = lstatSync(path);
          val = `${dev}:${ino}`;
        } catch {
          val = null;
        }
        this.#identityCache.set(path, val);
        return val;
      }
      identityRealpath(path) {
        const cached = this.#identityRealpathCache.get(path);
        if (cached) {
          return cached;
        }
        const promise = PromisePrototypeThen(realpath(path), null, () => null);
        this.#identityRealpathCache.set(path, promise);
        return promise;
      }
      identityRealpathSync(path) {
        const cached = this.#identityRealpathCache.get(path);
        if (cached && !(cached instanceof Promise)) {
          return cached;
        }
        let val;
        try {
          val = realpathSyncNative(path);
        } catch {
          val = null;
        }
        this.#identityRealpathCache.set(path, val);
        return val;
      }
      realpath(path) {
        const cached = this.#realpathCache.get(path);
        if (cached) {
          return cached;
        }
        const promise = PromisePrototypeThen(realpath(path), null, () => null);
        this.#realpathCache.set(path, promise);
        return promise;
      }
      realpathSync(path) {
        const cached = this.#realpathCache.get(path);
        if (cached && !(cached instanceof Promise)) {
          return cached;
        }
        let val;
        try {
          val = realpathSync(path);
        } catch {
          val = null;
        }
        this.#realpathCache.set(path, val);
        return val;
      }
      addToStatCache(path, val) {
        this.#statsCache.set(path, val);
      }
      async readdir(path) {
        const cached = this.#readdirCache.get(path);
        if (cached) {
          return cached;
        }
        const promise = PromisePrototypeThen(readdir(path, { __proto__: null, withFileTypes: true }), null, () => []);
        this.#readdirCache.set(path, promise);
        return promise;
      }
      readdirSync(path) {
        const cached = this.#readdirCache.get(path);
        if (cached) {
          return cached;
        }
        let val;
        try {
          val = readdirSync(path, { __proto__: null, withFileTypes: true });
        } catch {
          val = [];
        }
        this.#readdirCache.set(path, val);
        return val;
      }
      add(path, pattern) {
        let cache = this.#cache.get(path);
        if (!cache) {
          cache = new SafeSet();
          this.#cache.set(path, cache);
        }
        const originalSize = cache.size;
        pattern.indexes.forEach((index) => cache.add(pattern.cacheKey(index)));
        return cache.size !== originalSize + pattern.indexes.size;
      }
      seen(path, pattern, index) {
        return this.#cache.get(path)?.has(pattern.cacheKey(index));
      }
    }

    class DepthLimiter {
      #root;
      #maxDepth;
      #cache;
      #relativeCache = new SafeMap();

      constructor(root, maxDepth, cache) {
        this.#root = resolve(root);
        this.#maxDepth = maxDepth;
        this.#cache = cache;
      }

      #relativeCandidate(path) {
        const fullpath = resolve(this.#root, path);
        const pathFromRoot = relative(this.#root, fullpath);
        if (isWindows && !isOutsidePath(pathFromRoot)) {
          return {
            __proto__: null,
            pathFromRoot,
            caseVariantRoot: ancestorAtDepth(fullpath, pathFromRoot),
            differentPath: caseSensitiveRelative(this.#root, fullpath),
          };
        }
        if (isMacOS && !isAbsolute(pathFromRoot) && isOutsidePath(pathFromRoot)) {
          const foldedPathFromRoot = relative(
            StringPrototypeToLowerCase(this.#root),
            StringPrototypeToLowerCase(fullpath),
          );
          if (!isOutsidePath(foldedPathFromRoot)) {
            return {
              __proto__: null,
              pathFromRoot: foldedPathFromRoot,
              caseVariantRoot: ancestorAtDepth(fullpath, foldedPathFromRoot),
              differentPath: pathFromRoot,
            };
          }
        }
        return { __proto__: null, pathFromRoot };
      }

      #isSamePath(path, otherPath) {
        if (path === otherPath) {
          return true;
        }
        if (isWindows) {
          const realPath = this.#cache.identityRealpathSync(path);
          return realPath !== null &&
            realPath === this.#cache.identityRealpathSync(otherPath);
        }
        const identity = this.#cache.identitySync(path);
        return identity !== null &&
          identity === this.#cache.identitySync(otherPath);
      }

      async #isSamePathAsync(path, otherPath) {
        if (path === otherPath) {
          return true;
        }
        if (isWindows) {
          const realPath = await this.#cache.identityRealpath(path);
          return realPath !== null &&
            realPath === await this.#cache.identityRealpath(otherPath);
        }
        const identity = await this.#cache.identity(path);
        return identity !== null &&
          identity === await this.#cache.identity(otherPath);
      }

      #relativeFromRoot(path) {
        const cached = this.#relativeCache.get(path);
        if (cached !== undefined && !(cached instanceof Promise)) {
          return cached;
        }
        const candidate = this.#relativeCandidate(path);
        const relativePath = candidate.caseVariantRoot === undefined ||
            this.#isSamePath(this.#root, candidate.caseVariantRoot) ?
          candidate.pathFromRoot :
          candidate.differentPath;
        this.#relativeCache.set(path, relativePath);
        return relativePath;
      }

      #relativeFromRootAsync(path) {
        const cached = this.#relativeCache.get(path);
        if (cached !== undefined) {
          return cached;
        }
        const candidate = this.#relativeCandidate(path);
        if (candidate.caseVariantRoot === undefined) {
          this.#relativeCache.set(path, candidate.pathFromRoot);
          return candidate.pathFromRoot;
        }
        const promise = PromisePrototypeThen(
          this.#isSamePathAsync(this.#root, candidate.caseVariantRoot),
          (isSamePath) => (isSamePath ?
            candidate.pathFromRoot :
            candidate.differentPath),
        );
        this.#relativeCache.set(path, promise);
        return promise;
      }

      #ancestorCandidate(path) {
        const fullpath = resolve(this.#root, path);
        const rootFromPath = relative(fullpath, this.#root);
        if (isStrictDescendant(rootFromPath)) {
          return { __proto__: null, fullpath, needsIdentity: isWindows };
        }
        if (isMacOS) {
          const foldedRootFromPath = relative(
            StringPrototypeToLowerCase(fullpath),
            StringPrototypeToLowerCase(this.#root),
          );
          if (isStrictDescendant(foldedRootFromPath)) {
            return { __proto__: null, fullpath, needsIdentity: true };
          }
        }
        return null;
      }

      #isAncestorOfRoot(path) {
        const candidate = this.#ancestorCandidate(path);
        if (candidate === null) {
          return false;
        }
        if (!candidate.needsIdentity) {
          return true;
        }
        const realRoot = this.#cache.identityRealpathSync(this.#root);
        const realFullpath = this.#cache.identityRealpathSync(candidate.fullpath);
        if (realRoot === null || realFullpath === null) {
          return false;
        }
        const realRootFromPath = isWindows ?
          caseSensitiveRelative(realFullpath, realRoot) :
          relative(realFullpath, realRoot);
        return isStrictDescendant(realRootFromPath);
      }

      async #isAncestorOfRootAsync(path) {
        const candidate = this.#ancestorCandidate(path);
        if (candidate === null) {
          return false;
        }
        if (!candidate.needsIdentity) {
          return true;
        }
        const realRoot = await this.#cache.identityRealpath(this.#root);
        const realFullpath =
          await this.#cache.identityRealpath(candidate.fullpath);
        if (realRoot === null || realFullpath === null) {
          return false;
        }
        const realRootFromPath = isWindows ?
          caseSensitiveRelative(realFullpath, realRoot) :
          relative(realFullpath, realRoot);
        return isStrictDescendant(realRootFromPath);
      }

      includes(path) {
        return pathDepth(this.#relativeFromRoot(path)) <= this.#maxDepth;
      }

      async includesAsync(path) {
        return pathDepth(await this.#relativeFromRootAsync(path)) <= this.#maxDepth;
      }

      canTraverse(path, isAbsolutePattern) {
        return (isAbsolutePattern && this.#isAncestorOfRoot(path)) ||
          pathDepth(this.#relativeFromRoot(path)) < this.#maxDepth;
      }

      async canTraverseAsync(path, isAbsolutePattern) {
        return (isAbsolutePattern && await this.#isAncestorOfRootAsync(path)) ||
          pathDepth(await this.#relativeFromRootAsync(path)) < this.#maxDepth;
      }
    }

    function createDepthLimiter(root, maxDepth, cache) {
      if (maxDepth == null || maxDepth === Infinity) {
        return null;
      }
      validateInteger(maxDepth, 'options.maxDepth', 0);
      return new DepthLimiter(root, maxDepth, cache);
    }

    class Pattern {
      #pattern;
      #globStrings;
      indexes;
      symlinks;
      realpaths;
      last;
      isAbsolute;

      constructor(pattern, globStrings, indexes, symlinks, isAbsolute, realpaths = new SafeSet()) {
        this.#pattern = pattern;
        this.#globStrings = globStrings;
        this.indexes = indexes;
        this.symlinks = symlinks;
        this.isAbsolute = isAbsolute;
        this.realpaths = realpaths;
        this.last = pattern.length - 1;
      }

      isLast(isDirectory) {
        return this.indexes.has(this.last) ||
          (this.at(-1) === '' && isDirectory &&
          this.indexes.has(this.last - 1) && this.at(-2) === lazyMinimatch().GLOBSTAR);
      }
      isFirst() {
        return this.indexes.has(0);
      }
      get hasSeenSymlinks() {
        return ArrayPrototypeSome(ArrayFrom(this.indexes), (i) => !this.symlinks.has(i));
      }
      at(index) {
        return ArrayPrototypeAt(this.#pattern, index);
      }
      child(indexes, symlinks = new SafeSet(), realpaths = this.realpaths) {
        return new Pattern(this.#pattern, this.#globStrings, indexes, symlinks, this.isAbsolute, realpaths);
      }
      test(index, path) {
        if (index > this.#pattern.length) {
          return false;
        }
        const pattern = this.#pattern[index];
        if (pattern === lazyMinimatch().GLOBSTAR) {
          return true;
        }
        if (typeof pattern === 'string') {
          return pattern === path;
        }
        if (typeof pattern?.test === 'function') {
          return pattern.test(path);
        }
        return false;
      }

      cacheKey(index) {
        let key = '';
        for (let i = index; i < this.#globStrings.length; i++) {
          key += this.#globStrings[i];
          if (i !== this.#globStrings.length - 1) {
            key += '/';
          }
        }
        return key;
      }
    }

    class ResultSet extends SafeSet {
      #root = '.';
      #isExcluded = () => false;

      setup(root, isExcludedFn) {
        this.#root = root;
        this.#isExcluded = isExcludedFn;
      }

      add(value) {
        if (this.#isExcluded(resolve(this.#root, value))) {
          return false;
        }
        super.add(value);
        return true;
      }
    }

    class Glob {
      #root;
      #exclude;
      #cache = new Cache();
      #results = new ResultSet();
      #queue = [];
      #subpatterns = new SafeMap();
      #patterns;
      #withFileTypes;
      #followSymlinks = false;
      #depthLimiter;
      #isExcluded = () => false;
      constructor(pattern, options = kEmptyObject) {
        validateObject(options, 'options');
        const { exclude, cwd, followSymlinks, maxDepth, withFileTypes } = options;
        this.#root = toPathIfFileURL(cwd) ?? '.';
        if (followSymlinks != null) {
          validateBoolean(followSymlinks, 'options.followSymlinks');
          this.#followSymlinks = followSymlinks;
        }
        this.#depthLimiter =
          createDepthLimiter(this.#root, maxDepth, this.#cache);
        this.#withFileTypes = !!withFileTypes;
        if (exclude != null) {
          validateStringArrayOrFunction(exclude, 'options.exclude');
          if (ArrayIsArray(exclude)) {
            assert(typeof this.#root === 'string');

            const matchers = exclude
              .map((pattern) => resolve(this.#root, pattern))

              .map((pattern) => createMatcher(pattern, { nocaseMagicOnly: false }));
            this.#isExcluded = (value) =>
              matchers.some((matcher) => matcher.match(value));
            this.#results.setup(this.#root, this.#isExcluded);
          } else {
            this.#exclude = exclude;
          }
        }
        let patterns;
        if (typeof pattern === 'object') {
          validateStringArray(pattern, 'patterns');
          patterns = pattern;
        } else {
          validateString(pattern, 'patterns');
          patterns = [pattern];
        }
        this.matchers = ArrayPrototypeMap(patterns, (pattern) => createMatcher(pattern));
        this.#patterns = ArrayPrototypeFlatMap(this.matchers, (matcher) =>
          ArrayPrototypeMap(matcher.set, (pattern, i) => new Pattern(
            pattern,
            matcher.globParts[i],
            new SafeSet().add(0),
            new SafeSet(),
            isAbsolute(ArrayPrototypeJoin(matcher.globParts[i], sep)),
          )));
      }

      #addResult(path) {
        return (this.#depthLimiter === null ||
          this.#depthLimiter.includes(path)) &&
          this.#results.add(path);
      }

      async #addResultAsync(path) {
        return await this.#depthLimiter.includesAsync(path) &&
          this.#results.add(path);
      }

      #canTraverse(path, pattern) {
        return this.#depthLimiter === null ||
          this.#depthLimiter.canTraverse(path, pattern.isAbsolute);
      }

      async #canTraverseAsync(path, pattern) {
        return this.#depthLimiter.canTraverseAsync(path, pattern.isAbsolute);
      }

      globSync() {
        ArrayPrototypePush(this.#queue, { __proto__: null, path: '.', patterns: this.#patterns });
        while (this.#queue.length > 0) {
          const item = ArrayPrototypePop(this.#queue);
          for (let i = 0; i < item.patterns.length; i++) {
            this.#addSubpatterns(item.path, item.patterns[i]);
          }
          this.#subpatterns
            .forEach((patterns, path) => ArrayPrototypePush(this.#queue, { __proto__: null, path, patterns }));
          this.#subpatterns.clear();
        }
        return ArrayFrom(
          this.#results,
          this.#withFileTypes ? (path) => this.#cache.statSync(
            isAbsolute(path) ?
              path :
              join(this.#root, path),
          ) : undefined,
        );
      }
      #isDirectorySync(path, stat, pattern) {
        if (stat?.isDirectory()) {
          return true;
        }
        if (!stat?.isSymbolicLink()) {
          return false;
        }
        if (this.#followSymlinks) {
          return !!this.#cache.followStatSync(path)?.isDirectory();
        }
        return pattern.hasSeenSymlinks;
      }
      async #isDirectory(path, stat, pattern) {
        if (stat?.isDirectory()) {
          return true;
        }
        if (!stat?.isSymbolicLink()) {
          return false;
        }
        if (this.#followSymlinks) {
          return !!(await this.#cache.followStat(path))?.isDirectory();
        }
        return pattern.hasSeenSymlinks;
      }
      #nextRealpathsSync(path, isDirectory, pattern) {
        if (!this.#followSymlinks || !isDirectory) {
          return pattern.realpaths;
        }
        const real = this.#cache.realpathSync(path);
        if (real === null) {
          return pattern.realpaths;
        }
        const realpaths = cloneSet(pattern.realpaths);
        realpaths.add(real);
        return realpaths;
      }
      async #nextRealpaths(path, isDirectory, pattern) {
        if (!this.#followSymlinks || !isDirectory) {
          return pattern.realpaths;
        }
        const real = await this.#cache.realpath(path);
        if (real === null) {
          return pattern.realpaths;
        }
        const realpaths = cloneSet(pattern.realpaths);
        realpaths.add(real);
        return realpaths;
      }
      async #isCyclic(path, isDirectory, pattern) {
        if (!this.#followSymlinks || !isDirectory) {
          return false;
        }
        const real = await this.#cache.realpath(path);
        return real !== null && pattern.realpaths.has(real);
      }
      #isCyclicSync(path, isDirectory, pattern) {
        if (!this.#followSymlinks || !isDirectory) {
          return false;
        }
        const real = this.#cache.realpathSync(path);
        return real !== null && pattern.realpaths.has(real);
      }
      #addSubpattern(path, pattern) {
        if (this.#isExcluded(path)) {
          return;
        }
        const fullpath = resolve(this.#root, path);

        if (this.#isExcluded(`${fullpath}/`) && this.#cache.statSync(fullpath).isDirectory()) {
          return;
        }

        if (this.#exclude) {
          if (this.#withFileTypes) {
            const stat = this.#cache.statSync(path);
            if (stat !== null) {
              if (this.#exclude(stat)) {
                return;
              }
            }
          } else if (this.#exclude(path)) {
            return;
          }
        }
        if (!this.#subpatterns.has(path)) {
          this.#subpatterns.set(path, [pattern]);
        } else {
          ArrayPrototypePush(this.#subpatterns.get(path), pattern);
        }
      }
      #addSubpatterns(path, pattern) {
        const seen = this.#cache.add(path, pattern);
        if (seen) {
          return;
        }
        const fullpath = resolve(this.#root, path);
        const stat = this.#cache.statSync(fullpath);
        const last = pattern.last;
        const isDirectory = this.#isDirectorySync(fullpath, stat, pattern);
        const isLast = pattern.isLast(isDirectory);
        const isFirst = pattern.isFirst();

        if (this.#isExcluded(fullpath)) {
          return;
        }
        if (isFirst && isWindows && typeof pattern.at(0) === 'string' && StringPrototypeEndsWith(pattern.at(0), ':')) {

          this.#addSubpattern(`${pattern.at(0)}\\`, pattern.child(new SafeSet().add(1)));
          return;
        }
        if (isFirst && pattern.at(0) === '') {

          this.#addSubpattern('/', pattern.child(new SafeSet().add(1)));
          return;
        }
        if (isFirst && pattern.at(0) === '..') {

          this.#addSubpattern('../', pattern.child(new SafeSet().add(1)));
          return;
        }
        if (isFirst && pattern.at(0) === '.') {

          this.#addSubpattern('.', pattern.child(new SafeSet().add(1)));
          return;
        }

        if (isLast && typeof pattern.at(-1) === 'string') {

          const p = pattern.at(-1);
          const stat = this.#cache.statSync(join(fullpath, p));
          if (stat && (p || isDirectory)) {
            this.#addResult(join(path, p));
          }
          if (pattern.indexes.size === 1 && pattern.indexes.has(last)) {
            return;
          }
        } else if (isLast && pattern.at(-1) === lazyMinimatch().GLOBSTAR &&
         (path !== '.' || pattern.at(0) === '.' || (last === 0 && stat))) {

          this.#addResult(path);
        }

        if (!isDirectory ||
            !this.#canTraverse(path, pattern) ||
            this.#isCyclicSync(fullpath, isDirectory, pattern)) {
          return;
        }

        const nextRealpaths = this.#nextRealpathsSync(fullpath, isDirectory, pattern);

        let children;
        const firstPattern = pattern.indexes.size === 1 && pattern.at(pattern.indexes.values().next().value);
        if (typeof firstPattern === 'string') {
          const stat = this.#cache.statSync(join(fullpath, firstPattern));
          if (stat) {
            stat.name = firstPattern;
            children = [stat];
          } else {
            return;
          }
        } else {
          children = this.#cache.readdirSync(fullpath);
        }

        for (let i = 0; i < children.length; i++) {
          const entry = children[i];
          const entryPath = join(path, entry.name);
          const entryFullpath = join(fullpath, entry.name);
          this.#cache.addToStatCache(entryFullpath, entry);
          const entryIsDirectory = entry.isDirectory() ||
            (this.#followSymlinks && entry.isSymbolicLink() && !!this.#cache.followStatSync(entryFullpath)?.isDirectory());

          const subPatterns = new SafeSet();
          const nSymlinks = new SafeSet();
          for (const index of pattern.indexes) {

            const current = pattern.at(index);
            const nextIndex = index + 1;
            const next = pattern.at(nextIndex);
            const fromSymlink = !this.#followSymlinks && pattern.symlinks.has(index);

            if (current === lazyMinimatch().GLOBSTAR) {
              const isDot = entry.name[0] === '.';
              const nextMatches = pattern.test(nextIndex, entry.name);

              let nextNonGlobIndex = nextIndex;
              while (pattern.at(nextNonGlobIndex) === lazyMinimatch().GLOBSTAR) {
                nextNonGlobIndex++;
              }

              const matchesDot = isDot && pattern.test(nextNonGlobIndex, entry.name);

              if ((isDot && !matchesDot) ||
                  (this.#exclude && this.#exclude(this.#withFileTypes ? entry : entry.name))) {
                continue;
              }
              if (!fromSymlink && entryIsDirectory) {

                subPatterns.add(index);
              } else if (!fromSymlink && index === last) {

                this.#addResult(entryPath);
              }

              if (nextMatches && nextIndex === last && !isLast) {

                this.#addResult(entryPath);
              } else if (nextMatches && entryIsDirectory) {

                subPatterns.add(index + 2);
              }
              if ((nextMatches || pattern.at(0) === '.') &&
               entryIsDirectory && !fromSymlink) {

                subPatterns.add(nextIndex);
              }

              if (!this.#followSymlinks && entry.isSymbolicLink()) {
                nSymlinks.add(index);
              }

              if (next === '..' && entryIsDirectory) {

                const parent = join(path, '..');
                if (nextIndex < last) {
                  if (!this.#subpatterns.has(path) && !this.#cache.seen(path, pattern, nextIndex + 1)) {
                    this.#subpatterns.set(path, [pattern.child(new SafeSet().add(nextIndex + 1))]);
                  }
                  if (!this.#subpatterns.has(parent) && !this.#cache.seen(parent, pattern, nextIndex + 1)) {
                    this.#subpatterns.set(parent, [pattern.child(new SafeSet().add(nextIndex + 1))]);
                  }
                } else {
                  if (!this.#cache.seen(path, pattern, nextIndex)) {
                    this.#cache.add(path, pattern.child(new SafeSet().add(nextIndex)));
                    this.#addResult(path);
                  }
                  if (!this.#cache.seen(path, pattern, nextIndex) || !this.#cache.seen(parent, pattern, nextIndex)) {
                    this.#cache.add(parent, pattern.child(new SafeSet().add(nextIndex)));
                    this.#addResult(parent);
                  }
                }
              }
            }
            if (typeof current === 'string') {
              if (pattern.test(index, entry.name) && index !== last) {

                subPatterns.add(nextIndex);
              } else if (current === '.' && pattern.test(nextIndex, entry.name)) {

                if (nextIndex === last) {
                  this.#addResult(entryPath);
                } else {
                  subPatterns.add(nextIndex + 1);
                }
              }
            }
            if (typeof current === 'object' && pattern.test(index, entry.name)) {

              if (index === last) {
                this.#addResult(entryPath);
              } else if (entryIsDirectory) {
                subPatterns.add(nextIndex);
              }
            }
          }
          if (subPatterns.size > 0) {

            this.#addSubpattern(entryPath, pattern.child(subPatterns, nSymlinks, nextRealpaths));
          }
        }
      }

      async* glob() {
        ArrayPrototypePush(this.#queue, { __proto__: null, path: '.', patterns: this.#patterns });
        while (this.#queue.length > 0) {
          const item = ArrayPrototypePop(this.#queue);
          for (let i = 0; i < item.patterns.length; i++) {
            yield* this.#iterateSubpatterns(item.path, item.patterns[i]);
          }
          this.#subpatterns
            .forEach((patterns, path) => ArrayPrototypePush(this.#queue, { __proto__: null, path, patterns }));
          this.#subpatterns.clear();
        }
      }
      async* #iterateSubpatterns(path, pattern) {
        const seen = this.#cache.add(path, pattern);
        if (seen) {
          return;
        }
        const fullpath = resolve(this.#root, path);
        const stat = await this.#cache.stat(fullpath);
        const last = pattern.last;
        const isDirectory = await this.#isDirectory(fullpath, stat, pattern);
        const isLast = pattern.isLast(isDirectory);
        const isFirst = pattern.isFirst();
        const finiteDepth = this.#depthLimiter !== null;

        if (this.#isExcluded(fullpath)) {
          return;
        }
        if (isFirst && isWindows && typeof pattern.at(0) === 'string' && StringPrototypeEndsWith(pattern.at(0), ':')) {

          this.#addSubpattern(`${pattern.at(0)}\\`, pattern.child(new SafeSet().add(1)));
          return;
        }
        if (isFirst && pattern.at(0) === '') {

          this.#addSubpattern('/', pattern.child(new SafeSet().add(1)));
          return;
        }
        if (isFirst && pattern.at(0) === '..') {

          this.#addSubpattern('../', pattern.child(new SafeSet().add(1)));
          return;
        }
        if (isFirst && pattern.at(0) === '.') {

          this.#addSubpattern('.', pattern.child(new SafeSet().add(1)));
          return;
        }

        if (isLast && typeof pattern.at(-1) === 'string') {

          const p = pattern.at(-1);
          const stat = await this.#cache.stat(join(fullpath, p));
          if (stat && (p || isDirectory)) {
            const result = join(path, p);
            if (!this.#results.has(result)) {
              if (!finiteDepth ?
                this.#results.add(result) :
                await this.#addResultAsync(result)) {
                yield this.#withFileTypes ? stat : result;
              }
            }
          }
          if (pattern.indexes.size === 1 && pattern.indexes.has(last)) {
            return;
          }
        } else if (isLast && pattern.at(-1) === lazyMinimatch().GLOBSTAR &&
         (path !== '.' || pattern.at(0) === '.' || (last === 0 && stat))) {

          if (!this.#results.has(path)) {
            if (!finiteDepth ?
              this.#results.add(path) :
              await this.#addResultAsync(path)) {
              yield this.#withFileTypes ? stat : path;
            }
          }
        }

        let canTraverse = true;
        if (isDirectory && finiteDepth) {
          canTraverse = await this.#canTraverseAsync(path, pattern);
        }
        if (!isDirectory ||
            !canTraverse ||
            await this.#isCyclic(fullpath, isDirectory, pattern)) {
          return;
        }

        const nextRealpaths = await this.#nextRealpaths(fullpath, isDirectory, pattern);

        let children;
        const firstPattern = pattern.indexes.size === 1 && pattern.at(pattern.indexes.values().next().value);
        if (typeof firstPattern === 'string') {
          const stat = await this.#cache.stat(join(fullpath, firstPattern));
          if (stat) {
            stat.name = firstPattern;
            children = [stat];
          } else {
            return;
          }
        } else {
          children = await this.#cache.readdir(fullpath);
        }

        for (let i = 0; i < children.length; i++) {
          const entry = children[i];
          const entryPath = join(path, entry.name);
          const entryFullpath = join(fullpath, entry.name);
          this.#cache.addToStatCache(entryFullpath, entry);
          const entryIsDirectory = entry.isDirectory() ||
            (this.#followSymlinks &&
             entry.isSymbolicLink() &&
             !!(await this.#cache.followStat(entryFullpath))?.isDirectory());

          const subPatterns = new SafeSet();
          const nSymlinks = new SafeSet();
          for (const index of pattern.indexes) {

            const current = pattern.at(index);
            const nextIndex = index + 1;
            const next = pattern.at(nextIndex);
            const fromSymlink = !this.#followSymlinks && pattern.symlinks.has(index);

            if (current === lazyMinimatch().GLOBSTAR) {
              const isDot = entry.name[0] === '.';
              const nextMatches = pattern.test(nextIndex, entry.name);

              let nextNonGlobIndex = nextIndex;
              while (pattern.at(nextNonGlobIndex) === lazyMinimatch().GLOBSTAR) {
                nextNonGlobIndex++;
              }

              const matchesDot = isDot && pattern.test(nextNonGlobIndex, entry.name);

              if ((isDot && !matchesDot) ||
                  (this.#exclude && this.#exclude(this.#withFileTypes ? entry : entry.name))) {
                continue;
              }
              if (!fromSymlink && entryIsDirectory) {

                subPatterns.add(index);
              } else if (!fromSymlink && index === last) {

                if (!this.#results.has(entryPath) &&
                    (!finiteDepth ?
                      this.#results.add(entryPath) :
                      await this.#addResultAsync(entryPath))) {
                  yield this.#withFileTypes ? entry : entryPath;
                }
              }

              if (nextMatches && nextIndex === last && !isLast) {

                if (!this.#results.has(entryPath) &&
                    (!finiteDepth ?
                      this.#results.add(entryPath) :
                      await this.#addResultAsync(entryPath))) {
                  yield this.#withFileTypes ? entry : entryPath;
                }
              } else if (nextMatches && entryIsDirectory) {

                subPatterns.add(index + 2);
              }
              if ((nextMatches || pattern.at(0) === '.') &&
               entryIsDirectory && !fromSymlink) {

                subPatterns.add(nextIndex);
              }

              if (!this.#followSymlinks && entry.isSymbolicLink()) {
                nSymlinks.add(index);
              }

              if (next === '..' && entryIsDirectory) {

                const parent = join(path, '..');
                if (nextIndex < last) {
                  if (!this.#subpatterns.has(path) && !this.#cache.seen(path, pattern, nextIndex + 1)) {
                    this.#subpatterns.set(path, [pattern.child(new SafeSet().add(nextIndex + 1))]);
                  }
                  if (!this.#subpatterns.has(parent) && !this.#cache.seen(parent, pattern, nextIndex + 1)) {
                    this.#subpatterns.set(parent, [pattern.child(new SafeSet().add(nextIndex + 1))]);
                  }
                } else {
                  if (!this.#cache.seen(path, pattern, nextIndex)) {
                    this.#cache.add(path, pattern.child(new SafeSet().add(nextIndex)));
                    if (!this.#results.has(path)) {
                      if (!finiteDepth ?
                        this.#results.add(path) :
                        await this.#addResultAsync(path)) {
                        yield this.#withFileTypes ? this.#cache.statSync(fullpath) : path;
                      }
                    }
                  }
                  if (!this.#cache.seen(path, pattern, nextIndex) || !this.#cache.seen(parent, pattern, nextIndex)) {
                    this.#cache.add(parent, pattern.child(new SafeSet().add(nextIndex)));
                    if (!this.#results.has(parent)) {
                      if (!finiteDepth ?
                        this.#results.add(parent) :
                        await this.#addResultAsync(parent)) {
                        yield this.#withFileTypes ? this.#cache.statSync(join(this.#root, parent)) : parent;
                      }
                    }
                  }
                }
              }
            }
            if (typeof current === 'string') {
              if (pattern.test(index, entry.name) && index !== last) {

                subPatterns.add(nextIndex);
              } else if (current === '.' && pattern.test(nextIndex, entry.name)) {

                if (nextIndex === last) {
                  if (!this.#results.has(entryPath)) {
                    if (!finiteDepth ?
                      this.#results.add(entryPath) :
                      await this.#addResultAsync(entryPath)) {
                      yield this.#withFileTypes ? entry : entryPath;
                    }
                  }
                } else {
                  subPatterns.add(nextIndex + 1);
                }
              }
            }
            if (typeof current === 'object' && pattern.test(index, entry.name)) {

              if (index === last) {
                if (!this.#results.has(entryPath)) {
                  if (!finiteDepth ?
                    this.#results.add(entryPath) :
                    await this.#addResultAsync(entryPath)) {
                    yield this.#withFileTypes ? entry : entryPath;
                  }
                }
              } else if (entryIsDirectory) {
                subPatterns.add(nextIndex);
              }
            }
          }
          if (subPatterns.size > 0) {

            this.#addSubpattern(entryPath, pattern.child(subPatterns, nSymlinks, nextRealpaths));
          }
        }
      }
    }

    const kGlobPatternCacheLimit = 250;
    const patternFnCache = new SafeMap();

    function matchGlobPattern(path, pattern, windows = isWindows) {
      validateString(path, 'path');
      validateString(pattern, 'pattern');

      const cacheKey = `${windows ? 'win32' : 'posix'}:${pattern}`;
      let matcher;
      if (patternFnCache.has(cacheKey)) {
        matcher = patternFnCache.get(cacheKey);
      } else {
        matcher = createMatcher(pattern, {
          kEmptyObject,
          platform: windows ? 'win32' : 'posix',
        });
        patternFnCache.set(cacheKey, matcher);

        if (patternFnCache.size >= kGlobPatternCacheLimit) {
          patternFnCache.delete(patternFnCache.keys().next().value);
        }
      }

      return matcher.match(path);
    }

    module.exports = {
      __proto__: null,
      Glob,
      createMatcher,
      matchGlobPattern,
    };
  },

  "internal/streams/fast-utf8-stream": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      MathMax,
      SymbolDispose,
    } = primordials;

    const {
      sleep,
      kEmptyObject,
    } = require('internal/util');

    const {
      Buffer,
    } = require('buffer');

    const {
      isArrayBufferView,
    } = require('internal/util/types');

    const fs = require('fs');
    const EventEmitter = require('events');
    const path = require('path');
    const {
      clearInterval,
      setInterval,
      setTimeout,
    } = require('timers');
    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_STATE,
        ERR_OPERATION_FAILED,
      },
    } = require('internal/errors');

    const {
      validateBoolean,
      validateFunction,
      validateObject,
      validateOneOf,
      validateString,
      validateUint32,
    } = require('internal/validators');

    const BUSY_WRITE_TIMEOUT = 100;
    const kEmptyBuffer = Buffer.allocUnsafe(0);

    const kMaxWrite = 16 * 1024;
    const kContentModeBuffer = 'buffer';
    const kContentModeUtf8 = 'utf8';
    const kNullPrototype = { __proto__: null };

    class Utf8Stream extends EventEmitter {
      #len = 0;
      #fd = -1;
      #bufs = [];
      #lens = [];
      #writing = false;
      #ending = false;
      #reopening = false;
      #asyncDrainScheduled = false;
      #flushPending = false;
      #hwm = 16387;
      #file = null;
      #destroyed = false;
      #minLength = 0;
      #maxLength = 0;
      #maxWrite = kMaxWrite;
      #opening = false;
      #periodicFlush = 0;
      #periodicFlushTimer = undefined;
      #sync = false;
      #fsync = false;
      #append = true;
      #mode = 0o666;
      #retryEAGAIN = () => true;
      #mkdir = false;
      #writingBuf = '';
      #write;
      #flush;
      #flushSync;
      #actualWrite;
      #fsWriteSync;
      #fsWrite;
      #fs;

      constructor(options = kNullPrototype) {
        validateObject(options, 'options');
        let {
          fd,
        } = options;
        const {
          dest,
          minLength,
          maxLength,
          maxWrite,
          periodicFlush,
          sync,
          append = true,
          mkdir,
          retryEAGAIN,
          fsync,
          contentMode = kContentModeUtf8,
          mode,

          fs: overrideFs = kEmptyObject,
        } = options;

        super();

        fd ??= dest;

        validateObject(overrideFs, 'options.fs');
        this.#fs = { ...fs, ...overrideFs };
        validateFunction(this.#fs.write, 'options.fs.write');
        validateFunction(this.#fs.writeSync, 'options.fs.writeSync');
        validateFunction(this.#fs.fsync, 'options.fs.fsync');
        validateFunction(this.#fs.fsyncSync, 'options.fs.fsyncSync');
        validateFunction(this.#fs.close, 'options.fs.close');
        validateFunction(this.#fs.open, 'options.fs.open');
        validateFunction(this.#fs.mkdir, 'options.fs.mkdir');
        validateFunction(this.#fs.mkdirSync, 'options.fs.mkdirSync');

        this.#hwm = MathMax(minLength || 0, this.#hwm);
        this.#minLength = minLength || 0;
        this.#maxLength = maxLength || 0;
        this.#maxWrite = maxWrite || kMaxWrite;
        this.#periodicFlush = periodicFlush || 0;
        this.#sync = sync || false;
        this.#fsync = fsync || false;
        this.#append = append || false;
        this.#mode = mode;
        this.#retryEAGAIN = retryEAGAIN || (() => true);
        this.#mkdir = mkdir || false;

        validateUint32(this.#hwm, 'options.hwm');
        validateUint32(this.#minLength, 'options.minLength');
        validateUint32(this.#maxLength, 'options.maxLength');
        validateUint32(this.#maxWrite, 'options.maxWrite');
        validateUint32(this.#periodicFlush, 'options.periodicFlush');
        validateBoolean(this.#sync, 'options.sync');
        validateBoolean(this.#fsync, 'options.fsync');
        validateBoolean(this.#append, 'options.append');
        validateBoolean(this.#mkdir, 'options.mkdir');
        validateFunction(this.#retryEAGAIN, 'options.retryEAGAIN');
        validateOneOf(contentMode, 'options.contentMode', [kContentModeBuffer, kContentModeUtf8]);

        if (contentMode === kContentModeBuffer) {
          this.#writingBuf = kEmptyBuffer;
          this.#write = (...args) => this.#writeBuffer(...args);
          this.#flush = (...args) => this.#flushBuffer(...args);
          this.#flushSync = (...args) => this.#flushBufferSync(...args);
          this.#actualWrite = (...args) => this.#actualWriteBuffer(...args);
          this.#fsWriteSync = () => this.#fs.writeSync(this.#fd, this.#writingBuf);
          this.#fsWrite = () => this.#fs.write(this.#fd, this.#writingBuf, (...args) => {
            return this.#release(...args);
          });
        } else {
          this.#writingBuf = '';
          this.#write = (...args) => this.#writeUtf8(...args);
          this.#flush = (...args) => this.#flushUtf8(...args);
          this.#flushSync = (...args) => this.#flushSyncUtf8(...args);
          this.#actualWrite = (...args) => this.#actualWriteUtf8(...args);
          this.#fsWriteSync = () => this.#fs.writeSync(this.#fd, this.#writingBuf, 'utf8');
          this.#fsWrite = () => this.#fs.write(this.#fd, this.#writingBuf, 'utf8', (...args) => {
            return this.#release(...args);
          });
        }

        if (typeof fd === 'number') {
          this.#fd = fd;
          process.nextTick(() => this.emit('ready'));
        } else if (typeof fd === 'string') {
          this.#openFile(fd);
        } else {
          throw new ERR_INVALID_ARG_TYPE('fd', ['number', 'string'], fd);
        }
        if (this.#minLength >= this.#maxWrite) {
          throw new ERR_INVALID_ARG_VALUE.RangeError('minLength', this.#minLength,
                                                     `should be smaller than maxWrite (${this.#maxWrite})`);
        }

        this.on('newListener', (name) => {
          if (name === 'drain') {
            this.#asyncDrainScheduled = false;
          }
        });

        if (this.#periodicFlush !== 0) {
          this.#periodicFlushTimer = setInterval(() => this.flush(null), this.#periodicFlush);
          this.#periodicFlushTimer.unref();
        }
      }

      write(data) {
        return this.#write(data);
      }

      flush(cb = function(_err) {}) { this.#flush(cb); }

      flushSync() { return this.#flushSync(); }

      reopen(file) {
        if (this.#destroyed) {
          throw new ERR_INVALID_STATE('Utf8Stream is destroyed');
        }

        if (this.#opening) {
          this.once('ready', () => this.reopen(file));
          return;
        }

        if (this.#ending) {
          return;
        }

        if (!this.#file) {
          throw new ERR_OPERATION_FAILED(
            'Unable to reopen a file descriptor, you must pass a file to SonicBoom');
        }

        if (file) {
          this.#file = file;
        }
        this.#reopening = true;

        if (this.#writing) {
          return;
        }

        const fd = this.#fd;
        this.once('ready', () => {
          if (fd !== this.#fd) {
            this.#fs.close(fd, (err) => {
              if (err) {
                return this.emit('error', err);
              }
            });
          }
        });

        this.#openFile(this.#file);
      }

      end() {
        if (this.#destroyed) {
          throw new ERR_INVALID_STATE('Utf8Stream is destroyed');
        }

        if (this.#opening) {
          this.once('ready', () => {
            this.end();
          });
          return;
        }

        if (this.#ending) {
          return;
        }

        this.#ending = true;

        if (this.#writing) {
          return;
        }

        if (this.#len > 0 && this.#fd >= 0) {
          this.#actualWrite();
        } else {
          this.#actualClose();
        }
      }

      destroy() {
        if (this.#destroyed) {
          return;
        }
        this.#actualClose();
      }

      get mode() { return this.#mode; }

      get file() { return this.#file; }

      get fd() { return this.#fd; }

      get minLength() { return this.#minLength; }

      get maxLength() { return this.#maxLength; }

      get writing() { return this.#writing; }

      get sync() { return this.#sync; }

      get fsync() { return this.#fsync; }

      get append() { return this.#append; }

      get periodicFlush() { return this.#periodicFlush; }

      get contentMode() {
        return this.#writingBuf instanceof Buffer ? kContentModeBuffer : kContentModeUtf8;
      }

      get mkdir() { return this.#mkdir; }

      [SymbolDispose]() { this.destroy(); }

      #release(err, n) {
        if (err) {
          if ((err.code === 'EAGAIN' || err.code === 'EBUSY') &&
              this.#retryEAGAIN(err, this.#writingBuf.length, this.#len - this.#writingBuf.length)) {
            if (this.#sync) {

              try {
                sleep(BUSY_WRITE_TIMEOUT);
                this.#release(undefined, 0);
              } catch (err) {
                this.#release(err);
              }
            } else {

              setTimeout(() => this.#fsWrite(), BUSY_WRITE_TIMEOUT);
            }
          } else {
            this.#writing = false;

            this.emit('error', err);
          }
          return;
        }

        this.emit('write', n);
        const releasedBufObj = releaseWritingBuf(this.#writingBuf, this.#len, n);
        this.#len = releasedBufObj.len;
        this.#writingBuf = releasedBufObj.writingBuf;

        if (this.#writingBuf.length) {
          if (!this.#sync) {
            this.#fsWrite();
            return;
          }

          try {
            do {
              const n = this.#fsWriteSync();
              const releasedBufObj = releaseWritingBuf(this.#writingBuf, this.#len, n);
              this.#len = releasedBufObj.len;
              this.#writingBuf = releasedBufObj.writingBuf;
            } while (this.#writingBuf.length);
          } catch (err) {
            this.#release(err);
            return;
          }
        }

        if (this.#fsync) {
          this.#fs.fsyncSync(this.#fd);
        }

        const len = this.#len;
        if (this.#reopening) {
          this.#writing = false;
          this.#reopening = false;
          this.reopen();
        } else if (len > this.#minLength) {
          this.#actualWrite();
        } else if (this.#ending) {
          if (len > 0) {
            this.#actualWrite();
          } else {
            this.#writing = false;
            this.#actualClose();
          }
        } else {
          this.#writing = false;
          if (this.#sync) {
            if (!this.#asyncDrainScheduled) {
              this.#asyncDrainScheduled = true;
              process.nextTick(() => this.#emitDrain());
            }
          } else {
            this.emit('drain');
          }
        }
      }

      #openFile(file) {
        this.#opening = true;
        this.#writing = true;
        this.#asyncDrainScheduled = false;

        const fileOpened = (err, fd) => {
          if (err) {
            this.#reopening = false;
            this.#writing = false;
            this.#opening = false;

            if (this.#sync) {
              process.nextTick(() => {
                if (this.listenerCount('error') > 0) {
                  this.emit('error', err);
                }
              });
            } else {
              this.emit('error', err);
            }
            return;
          }

          const reopening = this.#reopening;

          this.#fd = fd;
          this.#file = file;
          this.#reopening = false;
          this.#opening = false;
          this.#writing = false;

          if (this.#sync) {
            process.nextTick(() => this.emit('ready'));
          } else {
            this.emit('ready');
          }

          if (this.#destroyed) {
            return;
          }

          if ((!this.#writing && this.#len > this.#minLength) || this.#flushPending) {
            this.#actualWrite();
          } else if (reopening && !this.#writing) {

            process.nextTick(() => this.emit('drain'));
          }
        };

        const flags = this.#append ? 'a' : 'w';
        const mode = this.#mode;

        if (this.#sync) {
          try {
            if (this.#mkdir) this.#fs.mkdirSync(path.dirname(file), { recursive: true });
            const fd = this.#fs.openSync(file, flags, mode);
            fileOpened(null, fd);
          } catch (err) {
            fileOpened(err);
            throw err;
          }
        } else if (this.#mkdir) {
          this.#fs.mkdir(path.dirname(file), { recursive: true }, (err) => {
            if (err) return fileOpened(err);
            this.#fs.open(file, flags, mode, fileOpened);
          });
        } else {
          this.#fs.open(file, flags, mode, fileOpened);
        }
      }

      #emitDrain() {
        const hasListeners = this.listenerCount('drain') > 0;
        if (!hasListeners) return;
        this.#asyncDrainScheduled = false;
        this.emit('drain');
      }

      #actualClose() {
        if (this.#fd === -1) {
          this.once('ready', () => this.#actualClose());
          return;
        }

        if (this.#periodicFlushTimer !== undefined) {
          clearInterval(this.#periodicFlushTimer);
        }

        this.#destroyed = true;
        this.#bufs = [];
        this.#lens = [];

        const done = (err) => {
          if (err) {
            this.emit('error', err);
            return;
          }

          if (this.#ending && !this.#writing) {
            this.emit('finish');
          }
          this.emit('close');
        };

        const closeWrapped = () => {

          if (this.#fd !== 1 && this.#fd !== 2) {
            this.#fs.close(this.#fd, done);
          } else {
            done();
          }
        };

        try {
          this.#fs.fsync(this.#fd, closeWrapped);
        } catch {

        }
      }

      #actualWriteBuffer() {
        this.#writing = true;
        this.#writingBuf = this.#writingBuf.length ? this.#writingBuf : mergeBuf(this.#bufs.shift(), this.#lens.shift());

        if (this.#sync) {
          try {
            const written = this.#fs.writeSync(this.#fd, this.#writingBuf);
            this.#release(null, written);
          } catch (err) {
            this.#release(err);
          }
        } else {

          this.#writingBuf = Buffer.from(this.#writingBuf);
          this.#fs.write(this.#fd, this.#writingBuf, (...args) => this.#release(...args));
        }
      }

      #actualWriteUtf8() {
        this.#writing = true;
        this.#writingBuf ||= this.#bufs.shift() || '';

        if (this.#sync) {
          try {
            const written = this.#fs.writeSync(this.#fd, this.#writingBuf, 'utf8');
            this.#release(null, written);
          } catch (err) {
            this.#release(err);
          }
        } else {
          this.#fs.write(this.#fd, this.#writingBuf, 'utf8', (...args) => this.#release(...args));
        }
      }

      #flushBufferSync() {
        if (this.#destroyed) {
          throw new ERR_INVALID_STATE('Utf8Stream is destroyed');
        }

        if (this.#fd < 0) {
          throw new ERR_INVALID_STATE('Invalid file descriptor');
        }

        if (!this.#writing && this.#writingBuf.length > 0) {
          this.#bufs.unshift([this.#writingBuf]);
          this.#writingBuf = kEmptyBuffer;
        }

        let buf = kEmptyBuffer;
        while (this.#bufs.length || buf.length) {
          if (buf.length <= 0) {
            buf = mergeBuf(this.#bufs[0], this.#lens[0]);
          }
          try {
            const n = this.#fs.writeSync(this.#fd, buf);
            buf = buf.subarray(n);
            this.#len = MathMax(this.#len - n, 0);
            if (buf.length <= 0) {
              this.#bufs.shift();
              this.#lens.shift();
            }
          } catch (err) {
            const shouldRetry = err.code === 'EAGAIN' || err.code === 'EBUSY';
            if (shouldRetry && !this.#retryEAGAIN(err, buf.length, this.#len - buf.length)) {
              throw err;
            }

            sleep(BUSY_WRITE_TIMEOUT);
          }
        }
      }

      #flushSyncUtf8() {
        if (this.#destroyed) {
          throw new ERR_INVALID_STATE('Utf8Stream is destroyed');
        }

        if (this.#fd < 0) {
          throw new ERR_INVALID_STATE('Invalid file descriptor');
        }

        if (!this.#writing && this.#writingBuf.length > 0) {
          this.#bufs.unshift(this.#writingBuf);
          this.#writingBuf = '';
        }

        let buf = '';
        while (this.#bufs.length || buf) {
          if (buf.length <= 0) {
            buf = this.#bufs[0];
          }
          try {
            const n = this.#fs.writeSync(this.#fd, buf, 'utf8');
            const releasedBufObj = releaseWritingBuf(buf, this.#len, n);
            buf = releasedBufObj.writingBuf;
            this.#len = releasedBufObj.len;
            if (buf.length <= 0) {
              this.#bufs.shift();
            }
          } catch (err) {
            const shouldRetry = err.code === 'EAGAIN' || err.code === 'EBUSY';
            if (shouldRetry && !this.#retryEAGAIN(err, buf.length, this.#len - buf.length)) {
              throw err;
            }

            sleep(BUSY_WRITE_TIMEOUT);
          }
        }

        try {
          this.#fs.fsyncSync(this.#fd);
        } catch {

        }
      }

      #callFlushCallbackOnDrain(cb) {
        this.#flushPending = true;
        const onDrain = () => {

          if (!this.#fsync && !this.#destroyed) {
            try {
              this.#fs.fsync(this.#fd, (err) => {
                this.#flushPending = false;

                if (err?.code === 'EBADF') {
                  cb();
                  return;
                }
                cb(err);
              });
            } catch (err) {
              this.#flushPending = false;
              cb(err);
            }
          } else {
            this.#flushPending = false;
            cb();
          }
          this.off('error', onError);
        };
        const onError = (err) => {
          this.#flushPending = false;
          cb(err);
          this.off('drain', onDrain);
        };

        this.once('drain', onDrain);
        this.once('error', onError);
      }

      #flushBuffer(cb) {
        validateFunction(cb, 'cb');

        if (this.#destroyed) {
          const error = new ERR_INVALID_STATE('Utf8Stream is destroyed');
          if (cb) {
            cb(error);
            return;
          }

          throw error;
        }

        if (this.#minLength <= 0) {
          cb?.();
          return;
        }

        if (cb) {
          this.#callFlushCallbackOnDrain(cb);
        }

        if (this.#writing) {
          return;
        }

        if (this.#bufs.length === 0) {
          ArrayPrototypePush(this.#bufs, []);
          ArrayPrototypePush(this.#lens, 0);
        }

        this.#actualWrite();
      }

      #flushUtf8(cb) {
        validateFunction(cb, 'cb');

        if (this.#destroyed) {
          const error = new ERR_INVALID_STATE('Utf8Stream is destroyed');
          if (cb) {
            cb(error);
            return;
          }

          throw error;
        }

        if (this.#minLength <= 0) {
          cb?.();
          return;
        }

        if (cb) {
          this.#callFlushCallbackOnDrain(cb);
        }

        if (this.#writing) {
          return;
        }

        if (this.#bufs.length === 0) {
          ArrayPrototypePush(this.#bufs, '');
        }

        this.#actualWrite();
      }

      #writeBuffer(data) {
        if (this.#destroyed) {
          throw new ERR_INVALID_STATE('Utf8Stream is destroyed');
        }

        if (!isArrayBufferView(data)) {
          throw new ERR_INVALID_ARG_TYPE('data', ['Buffer', 'TypedArray', 'DataView'], data);
        }
        if (!Buffer.isBuffer(data)) {

          data = Buffer.from(data.buffer, data.byteOffset, data.byteLength);
        }

        const len = this.#len + data.length;
        const bufs = this.#bufs;
        const lens = this.#lens;

        if (this.#maxLength && len > this.#maxLength) {
          this.emit('drop', data);
          return this.#len < this.#hwm;
        }

        if (
          bufs.length === 0 ||
          lens[lens.length - 1] + data.length > this.#maxWrite
        ) {
          ArrayPrototypePush(bufs, [data]);
          ArrayPrototypePush(lens, data.length);
        } else {
          ArrayPrototypePush(bufs[bufs.length - 1], data);
          lens[lens.length - 1] += data.length;
        }

        this.#len = len;

        if (!this.#writing && this.#len >= this.#minLength) {
          this.#actualWrite();
        }

        return this.#len < this.#hwm;
      }

      #writeUtf8(data) {
        if (this.#destroyed) {
          throw new ERR_INVALID_STATE('Utf8Stream is destroyed');
        }
        validateString(data, 'data');

        const len = this.#len + data.length;
        const bufs = this.#bufs;

        if (this.#maxLength && len > this.#maxLength) {
          this.emit('drop', data);
          return this.#len < this.#hwm;
        }

        if (
          bufs.length === 0 ||
          bufs[bufs.length - 1].length + data.length > this.#maxWrite
        ) {
          ArrayPrototypePush(bufs, '' + data);
        } else {
          bufs[bufs.length - 1] += data;
        }

        this.#len = len;

        if (!this.#writing && this.#len >= this.#minLength) {
          this.#actualWrite();
        }

        return this.#len < this.#hwm;
      }
    }

    function releaseWritingBuf(writingBuf, len, n) {
      if (typeof writingBuf === 'string') {
        const byteLength = Buffer.byteLength(writingBuf);

        if (byteLength === n) {

          n = writingBuf.length;
        } else {

          const buf = Buffer.from(writingBuf);

          while (n > 0 && (buf[n] & 0xC0) === 0x80) {
            n--;
          }

          n = buf.subarray(0, n).toString().length;
        }
      }
      len = MathMax(len - n, 0);
      writingBuf = writingBuf.slice(n);
      return { writingBuf, len };
    }

    function mergeBuf(bufs, len) {
      if (bufs.length === 0) {
        return kEmptyBuffer;
      }

      if (bufs.length === 1) {
        return bufs[0];
      }

      return Buffer.concat(bufs, len);
    }

    module.exports = Utf8Stream;
  },
}, {
  "fs/promises": () => load("internal/fs/promises").exports,
  "util/types": () => internal.load("internal/util/types"),
  "internal/process/permission": () => ({ isEnabled: () => false, has: () => true }),
  "internal/event_target": internal.within(require, "spark:dom_events"),
  "internal/webstreams/readablestream": internal.within(require, "node:stream/web"),
  "internal/streams/utils": internal.within(require, "node:stream"),
  "internal/streams/destroy": internal.within(require, "node:stream"),
  "internal/blob": internal.within(require, "spark:blob"),
  "internal/worker/js_transferable": () => {
    const { privateSymbols } = internal.internalBinding("util");
    return {
      markTransferMode(object, cloneable, transferable) {
        object[privateSymbols.transfer_mode_private_symbol] =
          (cloneable ? 2 : 0) | (transferable ? 1 : 0);
      },
      kClone: Symbol("messaging_clone_symbol"),
      kDeserialize: Symbol("messaging_deserialize_symbol"),
      kTransfer: Symbol("messaging_transfer_symbol"),
      kTransferList: Symbol("messaging_transfer_list_symbol"),
    };
  },
});

module.exports = load("fs");
