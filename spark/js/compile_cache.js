"use strict";

// node's cache of compiled modules, as its src/compile_cache.cc keeps it: a file
// for each module in a folder that only one build of spark uses. What's in
// those files is what arc made of a module's source

const {
  closeSync, mkdirSync, openSync, readFileSync, renameSync, statSync, writeSync,
} = require("node:fs");
const path = require("node:path");
const process = require("node:process");
const { Buffer } = require("node:buffer");
const internal = require("spark:internal");

const FAILED = 0;
const ENABLED = 1;
const ALREADY_ENABLED = 2;
const DISABLED = 3;
const MAGIC = 0x8adfdbb2;
// it's followed by the sizes of the source and the cache, then their hashes
const HEADER_BYTES = 20;
const types = ["CommonJS", "ESM", "StrippedTypeScript"];

const isDebug = (process.env.NODE_DEBUG_NATIVE ?? "").toUpperCase().split(",").includes("COMPILE_CACHE");
let line = "";
// node writes one line in several parts
const debug = isDebug
  ? (text) => {
      line += text;
      if (!line.endsWith("\n")) return;
      process._rawDebug(line.slice(0, -1));
      line = "";
    }
  : undefined;

const reason = ({ errno, message }) =>
  errno === undefined ? message : internal.internalBinding("util").getSystemErrorMessage(errno);
const isGranted = (scope, resource) => internal.permission?.denied(scope, resource) === undefined;
const hex = (crc) => crc.toString(16).padStart(8, "0");

// turns a file's url into its path too
function normalized(file) {
  if (!file.startsWith("file://")) return path.normalize(file);
  return internal.load("internal/url").fileURLToPath(file);
}

// what's known of one module. Once its code is used, or is in its file, this no
// longer holds the bytes
class Entry {
  refreshed = false;
  persisted = false;
  hasCode = false;
  bytes;

  constructor(store, { key, type, filename, size, hash }) {
    Object.assign(this, { store, type, filename, size, hash });
    this.file = `${store.directory}/${hex(key)}`;
    this.read();
  }

  get about() {
    return `${types[this.type]} ${this.filename}`;
  }

  read() {
    debug?.(`[compile cache] reading cache from ${this.file} for ${this.about}...`);
    let data;
    try {
      data = readFileSync(this.file);
    } catch (error) {
      debug?.(` ${reason(error)}\n`);
      return;
    }
    if (data.length < HEADER_BYTES) {
      debug?.(`reading header failed, bytes read ${data.length}\n`);
      return;
    }
    const header = Array.from({ length: HEADER_BYTES / 4 }, (_, at) => data.readUInt32LE(at * 4));
    debug?.(`[${header.join(" ")}]...`);
    const bytes = data.subarray(HEADER_BYTES);
    const mismatch = this.mismatch(header, bytes);
    if (mismatch !== undefined) {
      const [what, expected, actual] = mismatch;
      debug?.(`${what} mismatch: expected ${expected}, actual ${actual}\n`);
      return;
    }
    this.bytes = bytes;
    this.hasCode = true;
    debug?.(` success, size=${bytes.length}\n`);
  }

  // the first thing in a file that isn't as it should be
  mismatch([magic, size, length, hash, sum], bytes) {
    if (magic !== MAGIC) return ["magic number", MAGIC, magic];
    if (size !== this.size) return ["code size", this.size, size];
    if (hash !== this.hash) return ["code hash", this.hash, hash];
    if (length !== bytes.length) return ["cache size", length, bytes.length];
    const actual = native.hash(bytes);
    return sum === actual ? undefined : ["cache hash", sum, actual];
  }

  // `save` gives the bytes of what was compiled, unless that came from here
  compiled(accepted, save) {
    const state = !this.hasCode ? "not initialized" : accepted ? "accepted" : "rejected";
    debug?.(`[compile cache] V8 code cache for ${this.about} was ${state}, `);
    if (accepted) {
      this.bytes = undefined;
      debug?.("keeping the in-memory entry\n");
    } else if (this.store.readOnly) {
      debug?.("read-only, not serializing\n");
    } else {
      debug?.(`${this.hasCode ? "refreshing" : "initializing"} the in-memory entry\n`);
      this.bytes = Buffer.from(save());
      this.hasCode = true;
      this.refreshed = true;
    }
  }

  // why it needn't be written, if so
  get settled() {
    if (!this.hasCode) return "the cache was not initialized";
    if (!this.refreshed) return "cache was the same";
    return this.persisted ? "cache was already persisted" : undefined;
  }

  // writes to another file first, so that nobody reads half of one
  persist() {
    const { settled } = this;
    if (settled !== undefined) {
      debug?.(`[compile cache] skip persisting ${this.about} because ${settled}\n`);
      return;
    }
    debug?.(
      `[compile cache] Creating temporary file for cache of ${this.filename} (${types[this.type]})...`,
    );
    const unique = Math.trunc(Math.random() * 36 ** 6).toString(36).padStart(6, "0");
    const temporary = `${this.file}.${unique}`;
    try {
      const fd = openSync(temporary, "wx", 0o600);
      debug?.(` -> ${temporary}\n`);
      const header = Buffer.alloc(HEADER_BYTES);
      const values = [MAGIC, this.size, this.bytes.length, this.hash, native.hash(this.bytes)];
      for (const [at, value] of values.entries()) header.writeUInt32LE(value, at * 4);
      debug?.(
        `[compile cache] writing cache for ${this.about} to temporary file ${temporary} [${values.join(" ")}]...`,
      );
      try {
        writeSync(fd, Buffer.concat([header, this.bytes]));
      } finally {
        closeSync(fd);
      }
      debug?.("success\n");
      debug?.(`[compile cache] Renaming ${temporary} to ${this.file}...`);
      renameSync(temporary, this.file);
      debug?.("success\n");
      this.persisted = true;
    } catch (error) {
      debug?.(`failed: ${reason(error)}\n`);
    }
  }
}

class Store {
  #entries = new Map();

  constructor(directory, portable, readOnly) {
    Object.assign(this, { directory, portable, readOnly });
  }

  entry(source, filename, type) {
    let name = filename;
    if (this.portable && (name.startsWith("/") || name.startsWith("file://"))) {
      name = path.relative(path.normalize(this.directory), normalized(name));
      debug?.(`[compile cache] using relative path ${name} from ${this.directory}\n`);
    }
    const key = native.hash(name, native.hash(Buffer.of(type)));
    const hash = native.hash(source);
    const known = this.#entries.get(key);
    if (known?.hash === hash) {
      if (known.hasCode && known.bytes === undefined) known.read();
      return known;
    }
    const size = Buffer.byteLength(source);
    const entry = new Entry(this, { key, type, filename, size, hash });
    this.#entries.set(key, entry);
    return entry;
  }

  flush() {
    if (this.readOnly) {
      debug?.("[compile cache] read-only, skipping persistence\n");
      return;
    }
    for (const entry of this.#entries.values()) entry.persist();
    debug?.("[compile cache] Clear deserialized cache.\n");
    this.#entries.clear();
  }
}

function open(base, portable, readOnly) {
  // others may read a portable one, so it's no one user's
  const user = portable ? "" : `-${process.getuid()}`;
  const tag = `${process.version}-${process.arch}-${native.tag()}${user}`;
  const resolved = path.resolve(base);
  const directory = `${resolved}/${tag}`;
  debug?.(`[compile cache] resolved path ${base} + ${tag} -> ${directory}\n`);
  const refused = [!readOnly && "write", "read"].find(
    (access) => access && !isGranted(`fs.${access}`, directory),
  );
  if (refused) {
    return [FAILED, `Skipping compile cache because ${refused} permission for ${directory} is not granted`];
  }
  if (readOnly) {
    const isFound = statSync(directory, { throwIfNoEntry: false })?.isDirectory() ?? false;
    debug?.(`[compile cache] read-only cache directory ${directory}...${isFound ? "found" : "not found"}\n`);
    if (!isFound) return [FAILED, `Cache directory does not exist (read-only): ${directory}`];
  } else {
    try {
      mkdirSync(directory, { recursive: true });
      debug?.(`[compile cache] creating cache directory ${directory}...success\n`);
    } catch (error) {
      debug?.(`[compile cache] creating cache directory ${directory}...${reason(error)}\n`);
      return [FAILED, `Cannot create cache directory: ${reason(error)}`];
    }
  }
  internal.compileCache = new Store(directory, portable, readOnly);
  return [ENABLED, "", resolved];
}

// its status, what's wrong and where the cache is
exports.enable = (base, portable, readOnly) => {
  if (process.env.NODE_DISABLE_COMPILE_CACHE !== undefined) {
    const message = "Disabled by NODE_DISABLE_COMPILE_CACHE";
    debug?.(`[compile cache] ${message}.\n`);
    return [DISABLED, message, ""];
  }
  if (internal.compileCache !== undefined) return [ALREADY_ENABLED, "", internal.compileCache.directory];
  const [status, message, directory = ""] = open(base, portable, readOnly);
  if (message !== "") debug?.(`[compile cache] ${message}\n`);
  return [status, message, directory];
};

exports.flush = () => {
  debug?.("[compile cache] module.flushCompileCache() requested.\n");
  internal.compileCache?.flush();
  debug?.("[compile cache] module.flushCompileCache() finished.\n");
};
