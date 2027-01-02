"use strict";

// node's permission model: what a program may do if it runs with --permission.
// Each binding that reaches outside asks here before it does what it's asked

const { Buffer } = require("node:buffer");
const { resolve } = require("node:path");
const internal = require("spark:internal");
const { getOptionValue } = internal;
const { fs: constants } = internal.internalBinding("constants");

// what errors and channels call each scope, and the option that allows it
const scopes = {
  __proto__: null,
  "fs": ["FileSystem", "fs", ""],
  "fs.read": ["FileSystemRead", "fs", "--allow-fs-read"],
  "fs.write": ["FileSystemWrite", "fs", "--allow-fs-write"],
  "child": ["ChildProcess", "child", "--allow-child-process"],
  "wasi": ["WASI", "wasi", "--allow-wasi"],
  "worker": ["WorkerThreads", "worker", "--allow-worker"],
  "inspector": ["Inspector", "inspector", "--allow-inspector"],
  "net": ["Net", "net", "--allow-net"],
  "addon": ["Addon", "addon", "--allow-addons"],
  "ffi": ["FFI", "ffi", "--allow-ffi"],
  "openssl.store": ["OpenSSLStore", "openssl-store", "--allow-openssl-store"],
};

const onlyWarns = () => getOptionValue("--permission-audit") !== false;

// the files and folders that may be read, or written
class Paths {
  #all = false;
  #granted = new Set();
  allow(path) {
    if (path === "*") this.#all = true;
    else this.#granted.add(withFolder(resolve(path)));
  }
  // one of several can't be taken back once all were allowed
  drop(path) {
    if (path === "") {
      this.#all = false;
      this.#granted.clear();
    } else {
      this.#granted.delete(withFolder(resolve(path)));
    }
  }
  has(path) {
    if (this.#all || path === "") return this.#all;
    const full = resolve(path);
    for (const granted of this.#granted) {
      const star = granted.indexOf("*");
      if (star === -1 ? full === granted : isWithin(full, granted.slice(0, star))) return true;
    }
    return false;
  }
}

const isWithin = (path, start) => path.startsWith(start) || `${path}/` === start;

// a folder stands for all that's in it
function withFolder(path) {
  let isFolder = false;
  try {
    isFolder = (unguarded.fs.stat(path)[1] & constants.S_IFMT) === constants.S_IFDIR;
  } catch {
    // it may be made later
  }
  return isFolder ? `${path.endsWith("/") ? path : `${path}/`}*` : path;
}

const reads = new Paths();
const writes = new Paths();
const allowed = new Set();

// runs code of our own that another permission lets do anything
let free = false;
function freely(run) {
  free = true;
  try {
    return run();
  } finally {
    free = false;
  }
}

function isAllowed(scope, resource) {
  if (free) return true;
  if (scope === "fs") return reads.has("") && writes.has("");
  if (scope === "fs.read") return reads.has(resource);
  if (scope === "fs.write") return writes.has(resource);
  return allowed.has(scope);
}

// says so on a channel, but not about what its listeners do
let publishing = false;
function publish(scope, resource, drop) {
  if (publishing) return;
  const { channel } = require("node:diagnostics_channel");
  const [permission, name] = scopes[scope];
  publishing = true;
  try {
    channel(`node:permission-model:${name}`).publish({ __proto__: null, permission, resource, drop });
  } finally {
    publishing = false;
  }
}

const textOf = (resource) =>
  typeof resource === "string" ? resource : Buffer.from(resource).toString();

function has(scope, resource = "") {
  if (isAllowed(scope, resource)) return true;
  publish(scope, resource, undefined);
  return false;
}

// undefined, or the error for something that isn't allowed
function denied(scope, resource = "") {
  const text = textOf(resource);
  if (has(scope, text) || onlyWarns()) return undefined;
  const [permission, , option] = scopes[scope];
  const error = new Error(
    `Access to this API has been restricted. ${option && `Use ${option} to manage permissions.`}`,
  );
  return Object.assign(error, { code: "ERR_ACCESS_DENIED", permission, resource: text });
}

function check(scope, resource) {
  const error = denied(scope, resource);
  if (error !== undefined) throw error;
}

internal.addBinding("permission", () =>
  Object.freeze({
    has(scope, resource) {
      if (!(scope in scopes) || resource?.length === 0) return false;
      return has(scope, resource === undefined ? "" : textOf(resource));
    },
    drop(scope, resource) {
      if (!(scope in scopes)) return;
      const text = resource === undefined ? "" : textOf(resource);
      if (scope !== "fs.write") {
        if (scope.startsWith("fs")) reads.drop(text);
        else allowed.delete(scope);
      }
      if (scope === "fs" || scope === "fs.write") writes.drop(text);
      publish(scope, text, true);
    },
  }),
);

// what each function of a binding needs, as scopes and what for
const nothing = () => [];
const reading = (path) => [["fs.read", path]];
const writing = (path) => [["fs.write", path]];
const changing = (from, to) => [["fs.read", from], ["fs.write", from], ["fs.write", to]];
const copying = (from, to) => [["fs.read", from], ["fs.write", to]];
function opening(path, flags) {
  const { O_RDONLY, O_WRONLY, O_RDWR, O_APPEND, O_CREAT, O_TRUNC } = constants;
  if (typeof path === "number") return [];
  const way = flags & (O_RDONLY | O_WRONLY | O_RDWR);
  const changes = way !== O_RDONLY || (flags & (O_APPEND | O_CREAT | O_TRUNC)) !== 0;
  return [...(way === O_WRONLY ? [] : reading(path)), ...(changes ? writing(path) : [])];
}

const files = {
  access: reading,
  existsSync: reading,
  stat: reading,
  statfs: reading,
  realpath: reading,
  readdir: reading,
  readlink: reading,
  open: opening,
  openFileHandle: opening,
  readFileUtf8: opening,
  writeFileUtf8: (path, _text, flags) => opening(path, flags),
  symlink: changing,
  link: changing,
  rename: changing,
  copyFile: copying,
  cpSyncCheckPaths: copying,
  cpSyncOverrideFile: copying,
  unlink: writing,
  rmdir: writing,
  rmSync: writing,
  mkdir: writing,
  mkdtemp: (prefix) => writing(`${textOf(prefix)}XXXXXX`),
  chmod: writing,
  chown: writing,
  lchown: writing,
  utimes: writing,
  lutimes: writing,
};
// these throw even if the answer would go to a callback
const atOnce = new Set([
  "symlink", "readlink", "rmdir", "mkdir", "chmod", "utimes", "lutimes", "openFileHandle",
]);

const firstError = (needs) => {
  for (const [scope, resource] of needs) {
    const error = denied(scope, resource);
    if (error !== undefined) return error;
  }
  return undefined;
};

function guardFiles(binding) {
  const guarded = { ...binding };
  for (const [name, needs] of Object.entries(files)) {
    const real = binding[name];
    guarded[name] = (...args) => {
      const error = firstError(needs(...args));
      if (error === undefined) return real(...args);
      const { FSReqCallback, kUsePromises } = binding;
      const request = args.find((arg) => arg === kUsePromises || arg instanceof FSReqCallback);
      if (request === undefined || atOnce.has(name)) throw error;
      if (request === kUsePromises) return Promise.reject(error);
      request.oncomplete(error);
    };
  }
  for (const name of ["ReadFileJob", "WriteFileJob"]) {
    const { prototype } = binding[name];
    const { run } = prototype;
    prototype.run = function (path) {
      return firstError(opening(path, this.flags)) ?? run.call(this, path);
    };
  }
  guardMethod(binding.StatWatcher.prototype, "start", reading);
  return guarded;
}

// has a method throw the error, or give it back where node's own code looks for
// one there
function guardMethod(prototype, name, needs, givesBack = false) {
  const real = prototype[name];
  prototype[name] = function (...args) {
    const error = firstError(needs.apply(this, args));
    if (error === undefined) return real.apply(this, args);
    if (givesBack) return error;
    throw error;
  };
}

function readingFirst(binding, name) {
  const real = binding[name];
  const guarded = (path, ...rest) => {
    check("fs.read", path);
    return real(path, ...rest);
  };
  return { ...binding, [name]: guarded };
}

const network = (resource = "") => [["net", resource]];
// the program's own streams were there before it started, and so was fork's channel
let channel;
const streams = (fd) =>
  fd <= 2 || fd === channel ? [] : network();

const guards = {
  __proto__: null,
  fs: guardFiles,
  fs_dir: ({ opendir, opendirSync }) => ({
    opendir(path, encoding, request) {
      const error = denied("fs.read", path);
      if (error === undefined) return opendir(path, encoding, request);
      if (request === undefined) throw error;
      request.oncomplete(error);
    },
    opendirSync(path) {
      check("fs.read", path);
      return opendirSync(path);
    },
  }),
  fs_event_wrap(binding) {
    guardMethod(binding.FSEvent.prototype, "start", reading);
    return binding;
  },
  blob: (binding) => readingFirst(binding, "createBlobFromFilePath"),
  modules: (binding) => readingFirst(binding, "readPackageJSON"),
  tcp_wrap(binding) {
    const { prototype } = binding.TCP;
    guardMethod(prototype, "open", streams);
    for (const name of ["bind", "bind6", "listen"]) guardMethod(prototype, name, () => network());
    for (const name of ["connect", "connect6"]) {
      guardMethod(prototype, name, (_request, address) => network(address), true);
    }
    return binding;
  },
  pipe_wrap(binding) {
    const { prototype } = binding.Pipe;
    guardMethod(prototype, "open", streams);
    guardMethod(prototype, "bind", network);
    for (const name of ["listen", "fchmod"]) guardMethod(prototype, name, () => network());
    guardMethod(prototype, "connect", (_request, name) => network(name), true);
    return binding;
  },
  udp_wrap(binding) {
    const { prototype } = binding.UDP;
    for (const name of ["bind", "bind6"]) guardMethod(prototype, name, network, true);
    const bare = ["open", "connect", "connect6", "disconnect", "send", "send6", "recvStart"];
    for (const name of bare) guardMethod(prototype, name, () => network());
    return binding;
  },
  cares_wrap({ getaddrinfo, getnameinfo, ...binding }) {
    const { prototype } = binding.ChannelWrap;
    for (const name of ["look", "getHostByAddr"]) {
      const real = prototype[name];
      prototype[name] = function (request, asked, ...rest) {
        const error = denied("net", asked);
        if (error === undefined) return real.call(this, request, asked, ...rest);
        internal.process().nextTick(() => request.oncomplete(error));
        return 0;
      };
    }
    return {
      ...binding,
      getaddrinfo: (request, host, ...rest) =>
        denied("net", host) ?? getaddrinfo(request, host, ...rest),
      getnameinfo(request, address, port) {
        const error = denied("net", address);
        if (error === undefined) return getnameinfo(request, address, port);
        request.oncomplete(error);
        return 0;
      },
    };
  },
  process_wrap(binding) {
    guardMethod(binding.Process.prototype, "spawn", (file) => [["child", file]]);
    return binding;
  },
  spawn_sync: ({ spawn }) => ({
    spawn(options) {
      check("child", options.file);
      return spawn(options);
    },
  }),
  process_methods: ({ chdir, loadEnvFile, execve, ...binding }) => ({
    ...binding,
    chdir(path) {
      check("fs.read", path);
      return chdir(path);
    },
    loadEnvFile(path) {
      check("fs.read", path);
      return loadEnvFile(path);
    },
    execve(file, ...rest) {
      check("child", file);
      return execve(file, ...rest);
    },
  }),
};

// the files as they are without a guard
const unguarded = {};
function guard(name, binding) {
  unguarded[name] ??= binding;
  return guards[name]?.(binding) ?? binding;
}

const load = internal.port(require, {
  "internal/process/permission": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      ObjectFreeze,
      StringPrototypeStartsWith,
    } = primordials;

    const permission = internalBinding('permission');
    const { validateString } = require('internal/validators');
    const { isUint8Array } = require('internal/util/types');
    const { isURL, fileURLToPath } = require('internal/url');

    let _permission;
    let _audit;
    let _ffi;

    function normalizeReference(scope, reference, name) {
      if (reference == null) {
        return reference;
      }

      if (isURL(reference)) {

        if (StringPrototypeStartsWith(scope, 'fs')) {
          return fileURLToPath(reference);
        }
        return reference.href;
      }

      if (isUint8Array(reference)) {

        return reference;
      }

      validateString(reference, name);
      return reference;
    }

    module.exports = ObjectFreeze({
      __proto__: null,
      isEnabled() {
        if (_permission === undefined) {
          const { getOptionValue } = require('internal/options');
          _permission = getOptionValue('--permission') || getOptionValue('--permission-audit');
        }
        return _permission;
      },
      isAuditMode() {
        if (_audit === undefined) {
          const { getOptionValue } = require('internal/options');
          _audit = getOptionValue('--permission-audit');
        }
        return _audit;
      },
      has(scope, reference) {
        validateString(scope, 'scope');
        return permission.has(scope, normalizeReference(scope, reference, 'reference'));
      },
      drop(scope, reference) {
        validateString(scope, 'scope');
        permission.drop(scope, normalizeReference(scope, reference, 'reference'));
      },
      availableFlags() {
        if (_ffi === undefined) {
          const { getOptionValue } = require('internal/options');
          _ffi = getOptionValue('--experimental-ffi');
        }

        const flags = [
          '--allow-fs-read',
          '--allow-fs-write',
          '--allow-addons',
          '--allow-child-process',
          '--allow-net',
          '--allow-inspector',
          '--allow-wasi',
          '--allow-worker',
          '--allow-openssl-store',
        ];

        if (_ffi) {
          ArrayPrototypePush(flags, '--allow-ffi');
        }

        return flags;
      },
    });
  },
});

const forProcess = load("internal/process/permission");

const risky = [
  ["--allow-addons", "PERM0001"],
  ["--allow-child-process", "PERM0002"],
  ["--allow-inspector", "PERM0004"],
  ["--allow-wasi", "PERM0005"],
  ["--allow-worker", "PERM0006"],
  ["--allow-openssl-store", "PERM0007"],
];

// takes the options as node's c++ does, and then warns as its
// lib/internal/process/pre_execution.js does. `entry` is the program's own file,
// which may be read
function setUp(entry) {
  const process = internal.process();
  channel = Number(process.env.NODE_CHANNEL_FD);
  internal.internalBinding("fs");
  for (const [scope, [, , option]] of Object.entries(scopes)) {
    if (!scope.startsWith("fs") && getOptionValue(option)) allowed.add(scope);
  }
  const readable = [...getOptionValue("--allow-fs-read")];
  if (entry !== undefined) readable.push(...getOptionValue("--require"), entry);
  for (const path of readable) reads.allow(path);
  for (const path of getOptionValue("--allow-fs-write")) writes.allow(path);

  process.binding = function binding(_module) {
    throw new (internal.load("internal/errors").codes.ERR_ACCESS_DENIED)("process.binding");
  };
  Object.freeze(require("node:path"));
  for (const [option, code] of risky) {
    if (!getOptionValue(option)) continue;
    process.emitWarning(
      `The flag ${option} must be used with extreme caution. ` +
        "It could invalidate the permission model.",
      "SecurityWarning",
      code,
    );
  }
  for (const option of ["--allow-fs-read", "--allow-fs-write"]) {
    const paths = getOptionValue(option);
    if (paths.length !== 1 || !paths[0].includes(",")) continue;
    process.emitWarning(
      `The ${option} CLI flag has changed. ` +
        "Passing a comma-separated list of paths is no longer valid. " +
        "Documentation can be found at " +
        "https://nodejs.org/api/permissions.html#file-system-permissions",
      "Warning",
    );
  }
  if (getOptionValue("--allow-net")) {
    process.emitWarning("The flag --allow-net is under experimental phase.", "ExperimentalWarning");
  }
  const linked = process._linkedBinding;
  process._linkedBinding = function (name) {
    check("addon", `${name}`);
    return linked.call(this, name);
  };
  Object.defineProperty(process, "permission", {
    enumerable: true,
    value: { has: forProcess.has, drop: forProcess.drop },
  });
}

module.exports = { guard, denied, check, freely, setUp, forProcess };
