"use strict";

// URLPattern, which node has from ada. The natives follow the url pattern
// standard: they read patterns and urls, and say what each pattern matches

const { markTransferMode } = require("spark:internal").transferable;

// in the order that node reads them from an object and lists them in a result
const parts = [
  "hash",
  "hostname",
  "password",
  "pathname",
  "port",
  "protocol",
  "search",
  "username",
];
const fields = ["baseURL", ...parts];
// what ignoreCase is for
const withCase = ["hash", "pathname", "search"];
const specialSchemes = ["http", "https", "ws", "wss", "ftp", "file"];

// what each pattern was compiled to, one component for each of `parts`
const patterns = new WeakMap();

const coded = (code, message) => Object.assign(new TypeError(message), { code });
const wrongType = (message) => coded("ERR_INVALID_ARG_TYPE", message);
const invalid = () => coded("ERR_INVALID_URL_PATTERN", "Failed to construct URLPattern");

const isObject = (value) =>
  (typeof value === "object" && value !== null) || typeof value === "function";

// gives a string, or an array of what the object has for each of `fields`.
// Like node, it takes anything but a string there for nothing
function readInput(input, message) {
  if (typeof input === "string") return input;
  if (input === undefined || input === null) return [];
  if (!isObject(input)) throw wrongType(message);
  return fields.map((name) => {
    const value = input[name];
    return typeof value === "string" ? value : undefined;
  });
}

function compile(name, pattern, special, ignoreCase) {
  const component = native.compile(name, pattern, special, ignoreCase);
  if (component === undefined) throw invalid();
  if (component.regexp !== undefined) {
    try {
      component.regexp = new RegExp(component.regexp, ignoreCase ? "vi" : "v");
    } catch {
      throw invalid();
    }
  }
  return component;
}

// what its regular expression's exec gives, and the same where it has none:
// then it matches one text, or as the only group anything
function match({ regexp, text }, input) {
  if (regexp !== undefined) return regexp.exec(input);
  return text === undefined || text === input ? [input, input] : null;
}

const isSpecial = (protocol) =>
  specialSchemes.some((scheme) => match(protocol, scheme) !== null);

function readPattern(input, baseURL) {
  if (typeof input !== "string") {
    if (baseURL !== undefined) throw invalid();
    return input;
  }
  const protocol = native.protocol(input);
  if (protocol === undefined && baseURL === undefined) throw invalid();
  const special = protocol !== undefined && isSpecial(compile("protocol", protocol));
  return [baseURL, ...native.split(input, special)];
}

function URLPattern(...args) {
  if (new.target === undefined) {
    throw coded("ERR_CONSTRUCT_CALL_REQUIRED", "Cannot call constructor without `new`");
  }
  const input = readInput(args[0], "Input must be an object or a string");
  let [, baseURL, options] = args;
  let message = "options must be an object";
  if (args.length < 3 && typeof baseURL !== "string") {
    options = baseURL;
    baseURL = undefined;
    message = "second argument must be a string or object";
  } else if (baseURL === undefined || baseURL === null) {
    baseURL = `${baseURL}`;
  } else if (typeof baseURL !== "string") {
    throw wrongType("second argument must be a string");
  }
  if (options !== undefined && options !== null && !isObject(options)) {
    throw wrongType(message);
  }
  const ignoreCase = Boolean(options?.ignoreCase);

  const texts = native.fill(...readPattern(input, baseURL));
  if (texts === undefined) throw invalid();
  const special = isSpecial(compile("protocol", texts[parts.indexOf("protocol")]));
  markTransferMode(this, false, false);
  patterns.set(
    this,
    parts.map((name, i) => compile(name, texts[i], special, ignoreCase && withCase.includes(name))),
  );
}

function componentsOf(pattern) {
  const components = patterns.get(pattern);
  if (components === undefined) throw new TypeError("Illegal invocation");
  return components;
}

// the input of `test` or `exec`, and the text it has for each of `parts` if
// it's a url
function readUrl([input, baseURL], action) {
  input = readInput(input, "URLPattern input needs to be a string or an object");
  if (baseURL === null) baseURL = "null";
  if (baseURL !== undefined && typeof baseURL !== "string") {
    throw wrongType("baseURL must be a string");
  }
  if (typeof input === "string") {
    const inputs = baseURL === undefined ? [input] : [input, baseURL];
    return { inputs, texts: native.readUrl(input, baseURL) };
  }
  if (baseURL !== undefined) {
    throw coded("ERR_OPERATION_FAILED", `Failed to ${action} URLPattern`);
  }
  const given = fields.map((name, i) => [name, input[i]]).filter(([, text]) => text !== undefined);
  return { inputs: [Object.fromEntries(given)], texts: native.readParts(...input) };
}

const methods = {
  exec(...args) {
    const components = componentsOf(this);
    const { inputs, texts } = readUrl(args, "exec");
    const results = [];
    for (let i = 0; i < parts.length; i++) {
      const found = texts && match(components[i], texts[i]);
      if (!found) return null;
      // node has them in a hash map, which mostly lists the last one first
      const groups = components[i].names.map((name, n) => [name, found[n + 1]]).reverse();
      results.push({ groups: Object.fromEntries(groups), input: texts[i] });
    }
    const [hash, hostname, password, pathname, port, protocol, search, username] = results;
    return {
      __proto__: null,
      hash,
      hostname,
      inputs,
      password,
      pathname,
      port,
      protocol,
      search,
      username,
    };
  },
  test(...args) {
    const components = componentsOf(this);
    const { texts } = readUrl(args, "test");
    return texts !== undefined && components.every((component, i) => match(component, texts[i]) !== null);
  },
};

// node makes this class in c++, so its getters have no names and come first
URLPattern.prototype = {};
const getter = (read) => ({
  get: (() => function () { return read(componentsOf(this)); })(),
  enumerable: true,
});
const listed = ["protocol", "username", "password", "hostname", "port", "pathname", "search", "hash"];
for (const name of listed) {
  const i = parts.indexOf(name);
  Object.defineProperty(URLPattern.prototype, name, getter((components) => components[i].pattern));
}
Object.defineProperties(URLPattern.prototype, {
  hasRegExpGroups: getter((components) => components.some((component) => component.hasRegExpGroups)),
  exec: { value: methods.exec, writable: true, enumerable: true, configurable: true },
  test: { value: methods.test, writable: true, enumerable: true, configurable: true },
  constructor: { value: URLPattern, writable: true, configurable: true },
  [Symbol.toStringTag]: { value: "URLPattern", configurable: true },
});

module.exports = { URLPattern };
