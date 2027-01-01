"use strict";

// node's Storage, sessionStorage and localStorage, as lib/internal/webstorage.js
// and src/node_webstorage.cc have them

const { Buffer } = require("node:buffer");
const internal = require("spark:internal");
const { QuotaExceededError } = require("spark:domexception");

const location = internal.load("internal/options").getOptionValue("--localstorage-file");
const inMemory = ":memory:";
const kConstructorKey = Symbol("kConstructorKey");
// what one storage may hold, in bytes of utf-16
const quota = 10 * 1024 * 1024;

const bytesOf = (key, value) => 2 * (key.length + value.length);

function coded(Base, code, message) {
  return Object.assign(new Base(message), { code });
}

// a line may be cut short if the program that wrote it had to stop
function changeOn(line) {
  try {
    return [JSON.parse(line)];
  } catch {
    return [];
  }
}

// keeps localStorage in a file. Node's is an sqlite database, which we have no way
// to read, so node and spark can't share one. Ours has a line that says what it is
// and then one of json for each change: [key, value], or [key] for an item that's
// gone. A change is added at once, and every use looks for those that others made,
// so that programs may share a file as in node
class File {
  static #opening = "spark localStorage 1";
  #fs = require("node:fs");
  #path;
  // which file it was when we last used it, and how long
  #inode;
  #size;

  constructor(path) {
    this.#path = require("node:path").resolve(path);
  }

  // the changes that make up the file, unless it's just as we left it
  read() {
    const stats = this.#try((fs, path) => fs.statSync(path, { throwIfNoEntry: false }));
    if (stats !== undefined && stats.ino === this.#inode && stats.size === this.#size) {
      return undefined;
    }
    if (!stats?.size) {
      this.#inode = this.#try((fs, path) => {
        fs.appendFileSync(path, File.#opening);
        return fs.statSync(path).ino;
      });
      this.#size = File.#opening.length;
      return [];
    }
    const text = this.#try((fs, path) => fs.readFileSync(path, "utf8"));
    const [opening, ...lines] = text.split("\n");
    if (opening !== File.#opening) {
      const message = opening.startsWith("SQLite")
        ? "the --localstorage-file is a database that node made, and spark can't read those"
        : "file is not a database";
      throw coded(Error, "ERR_INVALID_STATE", message);
    }
    this.#inode = stats.ino;
    this.#size = Buffer.byteLength(text);
    return lines.flatMap(changeOn);
  }

  add(change) {
    const line = `\n${JSON.stringify(change)}`;
    this.#try((fs, path) => fs.appendFileSync(path, line));
    this.#size += Buffer.byteLength(line);
  }

  // whether most of it can only be changes that no longer count, when `size` bytes
  // of items are left
  isStale(size) {
    return this.#size > 4 * size + 65536;
  }

  // a new file takes the old one's place in a single step, so there's always a
  // whole one. The next use reads it again
  replace(items) {
    const lines = Array.from(items, (item) => JSON.stringify(item));
    this.#try((fs, path) => {
      const real = fs.realpathSync(path);
      const next = `${real}.${internal.process().pid}`;
      const { mode } = fs.statSync(real);
      fs.writeFileSync(next, [File.#opening, ...lines].join("\n"), { mode });
      fs.renameSync(next, real);
    });
    this.#inode = undefined;
  }

  #try(step) {
    try {
      return step(this.#fs, this.#path);
    } catch {
      this.#inode = undefined;
      // node says no more than this either
      throw coded(Error, "ERR_INVALID_STATE", "unable to open database file");
    }
  }
}

// sqlite puts the keys in the order of their bytes, which are utf-16's with the
// low one first
function inOrder(keys) {
  return Array.from(keys, (key) => [Buffer.from(key, "utf16le"), key])
    .sort(([a], [b]) => Buffer.compare(a, b))
    .map(([, key]) => key);
}

// what one storage holds
class Items {
  #items = new Map();
  #size = 0;
  #keys;
  #file;

  constructor(location) {
    if (location !== inMemory) this.#file = new File(location);
  }

  get count() {
    return this.#now().size;
  }

  get keys() {
    const items = this.#now();
    return (this.#keys ??= inOrder(items.keys()));
  }

  get(key) {
    return this.#now().get(key) ?? null;
  }

  set(key, value) {
    const old = this.get(key);
    if (old === value) return;
    const freed = old === null ? 0 : bytesOf(key, old);
    if (this.#size - freed + bytesOf(key, value) > quota) {
      throw new QuotaExceededError("Setting the value exceeded the quota");
    }
    this.#save([key, value]);
  }

  delete(key) {
    if (this.get(key) !== null) this.#save([key]);
  }

  clear() {
    if (this.count === 0) return;
    this.#file?.replace([]);
    this.#empty();
  }

  #save(change) {
    this.#file?.add(change);
    this.#change(change);
    if (this.#file?.isStale(this.#size)) this.#file.replace(this.#items);
  }

  #change([key, value]) {
    const old = this.#items.get(key);
    if (old !== undefined) this.#size -= bytesOf(key, old);
    if (value === undefined) {
      this.#items.delete(key);
    } else {
      this.#items.set(key, value);
      this.#size += bytesOf(key, value);
    }
    if (old === undefined || value === undefined) this.#keys = undefined;
  }

  #empty() {
    this.#items.clear();
    this.#size = 0;
    this.#keys = undefined;
  }

  #now() {
    const changes = this.#file?.read();
    if (changes !== undefined) {
      this.#empty();
      for (const change of changes) this.#change(change);
    }
    return this.#items;
  }
}

// each storage's items, and what was set on it under a symbol, which doesn't
// count as an item. Both are found by the proxy and by its target
const insides = new WeakMap();

function load(storage, name) {
  const { items, symbols } = insides.get(storage);
  return typeof name === "symbol" ? symbols.get(name) : (items.get(name) ?? undefined);
}

function store(storage, name, value) {
  const { items, symbols } = insides.get(storage);
  if (typeof name === "symbol") symbols.set(name, value);
  else items.set(name, `${value}`);
  return true;
}

// an item shows up as a property, unless the prototype has one of that name. The
// target has no properties of its own
const traps = {
  get: (target, name, receiver) =>
    name in target ? Reflect.get(target, name, receiver) : load(target, name),
  has: (target, name) => name in target || load(target, name) !== undefined,
  set(target, name, value, receiver) {
    if (insides.get(receiver) !== insides.get(target)) {
      return Reflect.set(target, name, value, receiver);
    }
    return store(target, name, value);
  },
  defineProperty: (target, name, change) =>
    "value" in change ? store(target, name, change.value) : true,
  deleteProperty(target, name) {
    const { items, symbols } = insides.get(target);
    (typeof name === "symbol" ? symbols : items).delete(name);
    return true;
  },
  getOwnPropertyDescriptor(target, name) {
    const value = name in target ? undefined : load(target, name);
    if (value === undefined) return undefined;
    return { value, writable: true, enumerable: true, configurable: true };
  },
  ownKeys: (target) => insides.get(target).items.keys,
  preventExtensions() {
    throw new TypeError("Cannot prevent extensions");
  },
};

function Storage() {
  if (arguments[0] !== kConstructorKey) {
    throw coded(Error, "ERR_ILLEGAL_CONSTRUCTOR", "Illegal constructor");
  }
  const storage = new Proxy(this, traps);
  const inside = { items: new Items(arguments[1]), symbols: new Map() };
  insides.set(this, inside);
  insides.set(storage, inside);
  internal.exotics.add(storage);
  internal.transferable.markTransferMode(storage);
  internal.transferable.plain.add(storage);
  return storage;
}

function itemsOf(storage) {
  const inside = insides.get(storage);
  if (inside === undefined) throw new TypeError("Illegal invocation");
  return inside.items;
}

function need(given, count, method) {
  if (given.length >= count) return;
  const what = count === 1 ? "1 argument" : `${count} arguments`;
  const message = `Failed to execute '${method}' on 'Storage': ${what} required`;
  throw coded(TypeError, "ERR_MISSING_ARGS", message);
}

// node's functions say that they take no arguments, so these do too
const methods = Object.getOwnPropertyDescriptors({
  get length() {
    return itemsOf(this).count;
  },
  clear() {
    itemsOf(this).clear();
  },
  getItem() {
    const items = itemsOf(this);
    need(arguments, 1, "getItem");
    return items.get(`${arguments[0]}`);
  },
  key() {
    const items = itemsOf(this);
    need(arguments, 1, "key");
    return items.keys[arguments[0] | 0] ?? null;
  },
  removeItem() {
    const items = itemsOf(this);
    need(arguments, 1, "removeItem");
    items.delete(`${arguments[0]}`);
  },
  setItem() {
    const items = itemsOf(this);
    need(arguments, 2, "setItem");
    items.set(`${arguments[0]}`, `${arguments[1]}`);
  },
});
methods.length.configurable = false;
Object.defineProperties(Storage.prototype, methods);

let session;
let local;

module.exports = {
  Storage,
  get sessionStorage() {
    return (session ??= new Storage(kConstructorKey, inMemory));
  },
  get localStorage() {
    if (location === "") {
      internal.process().emitWarning(
        "localStorage is not available because --localstorage-file was not provided.",
        "ExperimentalWarning",
      );
      return undefined;
    }
    return (local ??= new Storage(kConstructorKey, location));
  },
};
