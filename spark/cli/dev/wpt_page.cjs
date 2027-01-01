"use strict";

// stands in for the page that the web platform tests' server makes around a
// script test, and prints one line for each result
//
//     wpt_page.cjs <the tests' folder> <the page's url> <title> <timeout> <script>...
//
// A script is a path from the tests' folder. This also runs in node, which shows
// what a test should give

const { readFileSync } = require("fs");
const { runInThisContext } = require("vm");

const [folder, href, title, limit, ...scripts] = process.argv.slice(2);
const { stringify } = JSON;
const exit = process.reallyExit.bind(process);

function print(kind, status, name, message) {
  const line = [kind, status, stringify(`${name}`), stringify(`${message ?? ""}`)];
  process.stdout.write(`wpt\t${line.join("\t")}\n`);
}

globalThis.self = globalThis;
if (href.includes(".window.")) globalThis.window = globalThis;
globalThis.location = {};
for (const name of [
  "href", "origin", "protocol", "host", "hostname", "port", "pathname", "search",
  "hash",
]) {
  location[name] = new URL(href)[name];
}
location.toString = () => href;
globalThis.GLOBAL = {
  isWindow: () => false,
  isWorker: () => false,
  isShadowRealm: () => false,
};
globalThis.Window ??= Object.getPrototypeOf(globalThis).constructor;
if (title !== "") globalThis.META_TITLE = title;
// what fetch resolves a relative url against, under undici's name for it
globalThis[Symbol.for("undici.globalOrigin.1")] = new URL(href);
// node's own runner has the same two for the tests in common/gc.js
if (typeof gc === "function") globalThis.gc = gc;

// the harness listens for errors that nobody caught the way a page does
const listeners = {};
const hasListen = "addEventListener" in globalThis;
if (!hasListen) {
  globalThis.addEventListener = (type, listener) => {
    listeners[type] = listener;
  };
}

async function read(path) {
  // the server fills in the names of its hosts in these
  if (path.includes(".sub.")) {
    return (await fetch(new URL(`/${path}`, href))).text();
  }
  return readFileSync(`${folder}/${path}`, "utf8");
}

function run(path, code) {
  runInThisContext(code, { filename: `${folder}/${path}` });
}

process.on("uncaughtException", (error, origin) => {
  const message = `${error?.name ? error : String(error)}`;
  if (origin === "unhandledRejection" && listeners.unhandledrejection) {
    listeners.unhandledrejection({ reason: error });
  } else if (listeners.error) {
    listeners.error({ message, error });
  } else {
    print("done", 1, message);
    exit(1);
  }
});

(async () => {
  const harness = "resources/testharness.js";
  const codes = await Promise.all([harness, ...scripts].map(read));
  // from here on nothing may wait, since the harness takes a test that is over
  // for the last one once promise jobs get to run
  run(harness, codes.shift());
  if (!hasListen) delete globalThis.addEventListener;
  add_result_callback(({ status, name, message }) => {
    print("test", status, name, message);
  });
  add_completion_callback((_tests, { status, message }) => {
    print("done", status, message ?? "");
    exit(0);
  });
  // a test may wait for something that will never happen
  setTimeout(() => timeout(), Number(limit));
  scripts.forEach((script, i) => run(script, codes[i]));
})();
