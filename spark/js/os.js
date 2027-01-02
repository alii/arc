"use strict";

const internal = require("spark:internal");
const machine = native.machine();
let facts;
// what the host says about the system, once something wants to know
const given = () => (facts ??= native.facts());

// what node reports for os.constants on each platform. The numbers are that
// platform's conventions, so we don't read any of them from the machine
const constantsFor = {
  linux: {
    __proto__: null,
    UV_UDP_REUSEADDR: 4,
    dlopen: {
      __proto__: null,
      RTLD_LAZY: 1,
      RTLD_NOW: 2,
      RTLD_GLOBAL: 256,
      RTLD_LOCAL: 0,
      RTLD_DEEPBIND: 8,
    },
    errno: {
      __proto__: null,
      E2BIG: 7,
      EACCES: 13,
      EADDRINUSE: 98,
      EADDRNOTAVAIL: 99,
      EAFNOSUPPORT: 97,
      EAGAIN: 11,
      EALREADY: 114,
      EBADF: 9,
      EBADMSG: 74,
      EBUSY: 16,
      ECANCELED: 125,
      ECHILD: 10,
      ECONNABORTED: 103,
      ECONNREFUSED: 111,
      ECONNRESET: 104,
      EDEADLK: 35,
      EDESTADDRREQ: 89,
      EDOM: 33,
      EDQUOT: 122,
      EEXIST: 17,
      EFAULT: 14,
      EFBIG: 27,
      EHOSTUNREACH: 113,
      EIDRM: 43,
      EILSEQ: 84,
      EINPROGRESS: 115,
      EINTR: 4,
      EINVAL: 22,
      EIO: 5,
      EISCONN: 106,
      EISDIR: 21,
      ELOOP: 40,
      EMFILE: 24,
      EMLINK: 31,
      EMSGSIZE: 90,
      EMULTIHOP: 72,
      ENAMETOOLONG: 36,
      ENETDOWN: 100,
      ENETRESET: 102,
      ENETUNREACH: 101,
      ENFILE: 23,
      ENOBUFS: 105,
      ENODATA: 61,
      ENODEV: 19,
      ENOENT: 2,
      ENOEXEC: 8,
      ENOLCK: 37,
      ENOLINK: 67,
      ENOMEM: 12,
      ENOMSG: 42,
      ENOPROTOOPT: 92,
      ENOSPC: 28,
      ENOSR: 63,
      ENOSTR: 60,
      ENOSYS: 38,
      ENOTCONN: 107,
      ENOTDIR: 20,
      ENOTEMPTY: 39,
      ENOTSOCK: 88,
      ENOTSUP: 95,
      ENOTTY: 25,
      ENXIO: 6,
      EOPNOTSUPP: 95,
      EOVERFLOW: 75,
      EPERM: 1,
      EPIPE: 32,
      EPROTO: 71,
      EPROTONOSUPPORT: 93,
      EPROTOTYPE: 91,
      ERANGE: 34,
      EROFS: 30,
      ESPIPE: 29,
      ESRCH: 3,
      ESTALE: 116,
      ETIME: 62,
      ETIMEDOUT: 110,
      ETXTBSY: 26,
      EWOULDBLOCK: 11,
      EXDEV: 18,
    },
    signals: {
      __proto__: null,
      SIGHUP: 1,
      SIGINT: 2,
      SIGQUIT: 3,
      SIGILL: 4,
      SIGTRAP: 5,
      SIGABRT: 6,
      SIGIOT: 6,
      SIGBUS: 7,
      SIGFPE: 8,
      SIGKILL: 9,
      SIGUSR1: 10,
      SIGSEGV: 11,
      SIGUSR2: 12,
      SIGPIPE: 13,
      SIGALRM: 14,
      SIGTERM: 15,
      SIGCHLD: 17,
      SIGSTKFLT: 16,
      SIGCONT: 18,
      SIGSTOP: 19,
      SIGTSTP: 20,
      SIGTTIN: 21,
      SIGTTOU: 22,
      SIGURG: 23,
      SIGXCPU: 24,
      SIGXFSZ: 25,
      SIGVTALRM: 26,
      SIGPROF: 27,
      SIGWINCH: 28,
      SIGIO: 29,
      SIGPOLL: 29,
      SIGPWR: 30,
      SIGSYS: 31,
    },
    priority: {
      __proto__: null,
      PRIORITY_LOW: 19,
      PRIORITY_BELOW_NORMAL: 10,
      PRIORITY_NORMAL: 0,
      PRIORITY_ABOVE_NORMAL: -7,
      PRIORITY_HIGH: -14,
      PRIORITY_HIGHEST: -20,
    },
  },
  darwin: {
    __proto__: null,
    UV_UDP_REUSEADDR: 4,
    dlopen: {
      __proto__: null,
      RTLD_LAZY: 1,
      RTLD_NOW: 2,
      RTLD_GLOBAL: 8,
      RTLD_LOCAL: 4,
    },
    errno: {
      __proto__: null,
      E2BIG: 7,
      EACCES: 13,
      EADDRINUSE: 48,
      EADDRNOTAVAIL: 49,
      EAFNOSUPPORT: 47,
      EAGAIN: 35,
      EALREADY: 37,
      EBADF: 9,
      EBADMSG: 94,
      EBUSY: 16,
      ECANCELED: 89,
      ECHILD: 10,
      ECONNABORTED: 53,
      ECONNREFUSED: 61,
      ECONNRESET: 54,
      EDEADLK: 11,
      EDESTADDRREQ: 39,
      EDOM: 33,
      EDQUOT: 69,
      EEXIST: 17,
      EFAULT: 14,
      EFBIG: 27,
      EHOSTUNREACH: 65,
      EIDRM: 90,
      EILSEQ: 92,
      EINPROGRESS: 36,
      EINTR: 4,
      EINVAL: 22,
      EIO: 5,
      EISCONN: 56,
      EISDIR: 21,
      ELOOP: 62,
      EMFILE: 24,
      EMLINK: 31,
      EMSGSIZE: 40,
      EMULTIHOP: 95,
      ENAMETOOLONG: 63,
      ENETDOWN: 50,
      ENETRESET: 52,
      ENETUNREACH: 51,
      ENFILE: 23,
      ENOBUFS: 55,
      ENODATA: 96,
      ENODEV: 19,
      ENOENT: 2,
      ENOEXEC: 8,
      ENOLCK: 77,
      ENOLINK: 97,
      ENOMEM: 12,
      ENOMSG: 91,
      ENOPROTOOPT: 42,
      ENOSPC: 28,
      ENOSR: 98,
      ENOSTR: 99,
      ENOSYS: 78,
      ENOTCONN: 57,
      ENOTDIR: 20,
      ENOTEMPTY: 66,
      ENOTSOCK: 38,
      ENOTSUP: 45,
      ENOTTY: 25,
      ENXIO: 6,
      EOPNOTSUPP: 102,
      EOVERFLOW: 84,
      EPERM: 1,
      EPIPE: 32,
      EPROTO: 100,
      EPROTONOSUPPORT: 43,
      EPROTOTYPE: 41,
      ERANGE: 34,
      EROFS: 30,
      ESPIPE: 29,
      ESRCH: 3,
      ESTALE: 70,
      ETIME: 101,
      ETIMEDOUT: 60,
      ETXTBSY: 26,
      EWOULDBLOCK: 35,
      EXDEV: 18,
    },
    signals: {
      __proto__: null,
      SIGHUP: 1,
      SIGINT: 2,
      SIGQUIT: 3,
      SIGILL: 4,
      SIGTRAP: 5,
      SIGABRT: 6,
      SIGIOT: 6,
      SIGBUS: 10,
      SIGFPE: 8,
      SIGKILL: 9,
      SIGUSR1: 30,
      SIGSEGV: 11,
      SIGUSR2: 31,
      SIGPIPE: 13,
      SIGALRM: 14,
      SIGTERM: 15,
      SIGCHLD: 20,
      SIGCONT: 19,
      SIGSTOP: 17,
      SIGTSTP: 18,
      SIGTTIN: 21,
      SIGTTOU: 22,
      SIGURG: 16,
      SIGXCPU: 24,
      SIGXFSZ: 25,
      SIGVTALRM: 26,
      SIGPROF: 27,
      SIGWINCH: 28,
      SIGIO: 23,
      SIGINFO: 29,
      SIGSYS: 12,
    },
    priority: {
      __proto__: null,
      PRIORITY_LOW: 19,
      PRIORITY_BELOW_NORMAL: 10,
      PRIORITY_NORMAL: 0,
      PRIORITY_ABOVE_NORMAL: -7,
      PRIORITY_HIGH: -14,
      PRIORITY_HIGHEST: -20,
    },
  },
};

const constants = constantsFor[machine.platform];
// node's can't be changed, other than the objects they're in
Object.freeze(constants.signals);
for (const object of [constants, ...Object.values(constants)]) {
  for (const name in object) {
    if (typeof object[name] === "number") {
      Object.defineProperty(object, name, { writable: false, configurable: false });
    }
  }
}

// node lets these be used where a string is wanted: `${os.platform}`
function reader(read) {
  read[Symbol.toPrimitive] = () => read();
  return read;
}
const fact = (name) => reader(() => given()[name]);

// a program can say with its environment where some folders are
const setTo = (...names) => {
  if (!require.reaches("node:process")) return undefined;
  const { env } = require("node:process");
  return names.map((name) => env[name]).find(Boolean);
};

function tmpdir() {
  const path = setTo("TMPDIR", "TMP", "TEMP") ?? given().tmpdir;
  return path.length > 1 && path.endsWith("/") ? path.slice(0, -1) : path;
}

function asked(syscall, ask) {
  try {
    return ask();
  } catch (code) {
    const errno = internal.errnoOf(code);
    const message = internal.internalBinding("uv").getErrorMessage(errno);
    const { ERR_SYSTEM_ERROR } = internal.load("internal/errors").codes;
    throw new ERR_SYSTEM_ERROR({ syscall, code, errno, message });
  }
}

// these files may be the ones that are loading this one
const validateInt32 = (...args) => internal.load("internal/validators").validateInt32(...args);

function getPriority(pid = 0) {
  validateInt32(pid, "pid");
  return asked("uv_os_getpriority", () => native.priority(pid));
}

function setPriority(pid, priority) {
  if (priority === undefined) [pid, priority] = [0, pid];
  validateInt32(pid, "pid");
  validateInt32(priority, "priority", -20, 19);
  asked("uv_os_setpriority", () => native.setPriority(pid, priority));
}

// with the encoding "buffer" the strings come back as Buffers, which needs the
// buffer module to have been passed
function userInfo(options) {
  if (typeof options !== "object") options = null;
  const user = {
    uid: given().uid,
    gid: given().gid,
    username: given().username,
    homedir: given().homedir,
    shell: given().shell,
  };
  if (options?.encoding === "buffer") {
    const { Buffer } = require("node:buffer");
    for (const key of ["username", "homedir", "shell"]) {
      if (user[key] !== null) user[key] = Buffer.from(user[key]);
    }
  }
  return user;
}

// how many bits of an address are the network's, or null if its mask has a hole
function prefixLength(netmask) {
  const isV6 = netmask.includes(":");
  const width = isV6 ? 16 : 8;
  let words = netmask.split(isV6 ? ":" : ".");
  if (isV6) {
    const [before, after = ""] = netmask.split("::");
    const head = before === "" ? [] : before.split(":");
    const tail = after === "" ? [] : after.split(":");
    words = [...head, ...new Array(8 - head.length - tail.length).fill("0"), ...tail];
  }
  const bits = words
    .map((word) => Number.parseInt(word, isV6 ? 16 : 10).toString(2).padStart(width, "0"))
    .join("");
  const length = bits.indexOf("0");
  if (length === -1) return bits.length;
  return bits.includes("1", length) ? null : length;
}

function networkInterfaces() {
  const found = {};
  for (const { name, address, netmask, mac, internal, scope } of native.interfaces()) {
    const family = address.includes(":") ? "IPv6" : "IPv4";
    const length = prefixLength(netmask);
    const entry = {
      address,
      netmask,
      family,
      mac,
      internal,
      cidr: length === null ? null : `${address}/${length}`,
    };
    if (family === "IPv6") entry.scopeid = scope;
    (found[name] ??= []).push(entry);
  }
  return found;
}

module.exports = {
  arch: reader(() => machine.arch),
  availableParallelism: fact("parallelism"),
  cpus: () => native.load().cpus,
  endianness: reader(() => machine.endianness),
  freemem: reader(() => native.load().free),
  getPriority,
  homedir: reader(() => setTo("HOME") ?? given().homedir),
  hostname: fact("hostname"),
  loadavg: () => native.load().averages,
  networkInterfaces,
  platform: reader(() => machine.platform),
  release: fact("release"),
  setPriority,
  tmpdir: reader(tmpdir),
  totalmem: reader(() => native.load().total),
  type: reader(() => (machine.platform === "darwin" ? "Darwin" : "Linux")),
  userInfo,
  uptime: reader(() => native.load().uptime),
  version: fact("version"),
  machine: fact("machine"),
};

Object.defineProperties(module.exports, {
  constants: {
    configurable: false,
    enumerable: true,
    value: constants,
  },
  EOL: {
    configurable: true,
    enumerable: true,
    writable: false,
    value: "\n",
  },
  devNull: {
    configurable: true,
    enumerable: true,
    writable: false,
    value: "/dev/null",
  },
});
