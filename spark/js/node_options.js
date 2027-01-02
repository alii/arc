"use strict";

// node's command line options, put together from every place that they can come
// from: the command line, NODE_OPTIONS, .env files, a config file and a few
// variables of their own. Reading each by node's rules is native

const joined = (texts) => texts.map((text) => `${text}\0`).join("");

// reads one place after the other, each an "e" for NODE_OPTIONS or an "l" for a
// command line, and its arguments
function read(places, isThread = false) {
  const [entries, readings, together] = native.readOptions(
    isThread,
    joined(places.map(([kind]) => kind)),
    home.process.argv[1] ?? "",
    ...places.map(([, args]) => joined(args)),
  );
  const values = { __proto__: null };
  for (const [name, value] of entries) values[name] = value;
  return {
    values,
    places: readings.map(([errors, forEngine, unknown]) => ({ errors, forEngine, unknown })),
    together,
  };
}

// variables that are options too. A "1" turns a switch on
const variables = {
  __proto__: null,
  NODE_PENDING_DEPRECATION: "--pending-deprecation",
  NODE_PRESERVE_SYMLINKS: "--preserve-symlinks",
  NODE_PRESERVE_SYMLINKS_MAIN: "--preserve-symlinks-main",
  NODE_USE_ENV_PROXY: "--use-env-proxy",
  NODE_USE_SYSTEM_CA: "--use-system-ca",
};
function fromVariables(env) {
  const options = Object.keys(variables)
    .filter((name) => env[name] === "1")
    .map((name) => variables[name]);
  const file = env.NODE_REDIRECT_WARNINGS;
  return file ? [...options, `--redirect-warnings=${file}`] : options;
}

// the process whose options these are, and how to say what an error's code means
let home;
// what was given, then that and the first values that were asked for since
let given;
let values;
// options that only V8 has, such as --expose-gc
const engine = { __proto__: null };
// what to write before the program runs, and what keeps it from running
const notes = [];
let problems = [];

function take({ values: taken, places }) {
  given = taken;
  // without this permission it's as if they had been turned off
  if (given["--permission"] && !given["--allow-addons"]) given["--addons"] = false;
  values = { __proto__: null, ...given };
  for (const { forEngine } of places) {
    for (const option of forEngine) {
      const [, off, name] = /^--?(no-?)?([^=]*)/.exec(option.replaceAll("_", "-"));
      engine[`--${name}`] = off === undefined;
    }
  }
}

function settle() {
  const { env, execArgv } = home.process;
  const turnedOn = ["l", fromVariables(env)];
  const words = native.wordsOf(env.NODE_OPTIONS ?? "");
  const line = ["l", execArgv];
  // what loads to read files has to go by something
  take(read([turnedOn, line]));
  const found = readEnvFiles(execArgv);
  const config = problems.length === 0 ? readConfig(execArgv) : undefined;
  if (problems.length > 0) return;

  const text = env.NODE_OPTIONS
    ?? (config?.forVariable ?? []).map((option) => ` ${option}`).join("") + (found.NODE_OPTIONS ?? "");
  const options = native.wordsOf(text);
  if (typeof options === "string") {
    problems = [options];
    return;
  }
  const result = read([turnedOn, ["e", options], ["l", config?.forLine ?? []], line]);
  for (const { errors, unknown } of result.places) {
    problems = errors.length > 0 ? errors : unknown.map((option) => `bad option: ${option}`);
    if (problems.length > 0) return;
  }
  problems = result.together;
  take(result);
  for (const name of Object.keys(found)) env[name] ??= found[name];
}

const textOf = (path) => {
  const full = path[0] === "/" ? path : `${home.process.cwd()}/${path}`;
  return home.decode(native.readFile(full));
};

function readEnvFiles(execArgv) {
  const found = { __proto__: null };
  for (const [path, isOptional] of native.envFiles(joined(execArgv))) {
    let text;
    try {
      text = textOf(path);
    } catch {
      if (isOptional) notes.push(`${path} not found. Continuing without it.`);
      else problems.push(`${path}: not found`);
      continue;
    }
    Object.assign(found, parseEnv(text));
  }
  return found;
}

function parseEnv(text) {
  const found = { __proto__: null };
  for (const [name, value] of native.parseEnv(text)) found[name] = value;
  return found;
}

// the config file of --experimental-config-file, as options that could have been
// in NODE_OPTIONS and ones from a command line
function readConfig(execArgv) {
  const option = "--experimental-config-file=";
  if (execArgv.some((arg) => arg.startsWith("--experimental-default-config-file="))) {
    problems = ["--experimental-default-config-file does not take an argument"];
    return;
  }
  const path = execArgv.findLast((arg) => arg.startsWith(option))?.slice(option.length);
  if (!path) return;
  let text;
  try {
    text = textOf(path);
  } catch (code) {
    notes.push(`Cannot read configuration from ${path}: ${home.messageOf(code)}`);
    problems = [`${path}: not found`];
    return;
  }
  const config = { path, forVariable: [], forLine: [] };
  try {
    takeConfig(rootOf(text, path), config, true);
  } catch (error) {
    if (!(error instanceof Invalid)) throw error;
    notes.push(error.message);
    problems = [`${path}: invalid content`];
    return;
  }
  // an option with a space in it would be two in NODE_OPTIONS
  if (native.wordsOf(config.forVariable.join(" ")).length !== config.forVariable.length) {
    problems = ["The number of NODE_OPTIONS doesn't match the number of flags in the config file"];
  }
  return config;
}

class Invalid extends Error {}
const refuse = (message) => {
  throw new Invalid(message);
};

// an object of a config file. Unlike one of js, it can have a field twice
class Fields {
  entries = [];
  get(name) {
    return this.entries.find(([key]) => key === name)?.[1];
  }
}

function parse(text) {
  JSON.parse(text);
  const tokens = text.match(/"(?:\\.|[^"\\])*"|[[\]{},:]|[^\s[\]{},:"]+/g);
  let at = 0;
  const value = () => {
    const token = tokens[at++];
    if (token !== "{" && token !== "[") return JSON.parse(token);
    const made = token === "{" ? new Fields() : [];
    while (tokens[at] !== "}" && tokens[at] !== "]") {
      if (tokens[at] === ",") at++;
      if (token === "[") {
        made.push(value());
        continue;
      }
      const name = JSON.parse(tokens[at]);
      at += 2;
      made.entries.push([name, value()]);
    }
    at++;
    return made;
  };
  return value();
}

function rootOf(text, path) {
  let root;
  try {
    root = parse(text);
  } catch {
    refuse(`Can't parse ${path}`);
  }
  if (!(root instanceof Fields)) refuse(`Root value unexpected not an object for ${path}\n`);
  const names = root.entries.map(([name]) => name).filter((name) => name !== "$schema");
  if (names.includes("configs") && names.some((name) => name !== "configs")) {
    refuse(`"configs" cannot be mixed with other configuration fields for ${path}`);
  }
  return root;
}

const sections = ["bench", "permission", "test", "watch"];

function takeConfig(root, config, mayChoose) {
  const { path } = config;
  const ours = Number.parseInt(home.process.versions.node);
  const seen = new Set();
  const turnedOn = [];
  for (const [name, value] of root.entries) {
    if (name === "$schema") continue;
    if (name === "nodeVersion") {
      if (!Number.isInteger(value)) {
        refuse(`"nodeVersion" value unexpected for ${path} (should be an integer)`);
      }
      if (value !== ours) {
        refuse(`"nodeVersion" ${value} does not match current Node.js version ${ours} for ${path}`);
      }
      continue;
    }
    if (name === "configs") {
      if (!mayChoose) refuse(`"configs" is not allowed inside a versioned config for ${path}`);
      if (!Array.isArray(value)) {
        refuse(`"configs" value unexpected for ${path} (should be an array)`);
      }
      takeConfig(chosen(value, ours, path), config, false);
      continue;
    }
    if (name === "testRunner") {
      refuse('the "testRunner" namespace has been removed. Use "test" instead.');
    }
    if (name !== "nodeOptions" && !sections.includes(name)) refuse(`Unknown namespace ${name}`);
    if (name !== "nodeOptions") turnedOn.push(name);
    if (!(value instanceof Fields)) {
      refuse(`"${name}" value unexpected for ${path} (should be an object)`);
    }
    takeSection(name, value, seen, name === "nodeOptions" ? config.forVariable : config.forLine);
  }
  // having a section turns on what it's about
  for (const name of new Set(turnedOn)) {
    if (!seen.has(`--${name}`)) config.forLine.push(`--${name}`);
  }
}

// the first config that is for this version of node
function chosen(configs, ours, path) {
  for (const [index, entry] of configs.entries()) {
    const unexpected = (field, kind) =>
      refuse(`"configs[${index}]${field}" value unexpected for ${path} (should be ${kind})`);
    if (!(entry instanceof Fields)) unexpected("", "an object");
    const version = entry.get("nodeVersion");
    if (version === undefined) refuse(`"configs[${index}].nodeVersion" is required for ${path}`);
    if (!Number.isInteger(version)) unexpected(".nodeVersion", "an integer");
    if (version !== ours) continue;
    const config = entry.get("config");
    if (config === undefined) refuse(`"configs[${index}].config" is required for ${path}`);
    if (!(config instanceof Fields)) unexpected(".config", "an object");
    return config;
  }
  refuse(`No config found for current Node.js version ${ours} in "configs" for ${path}`);
}

function takeSection(section, fields, seen, options) {
  const { byName } = everyOption();
  for (const [key, value] of fields.entries) {
    const name = `--${key}`;
    const info = byName[name];
    const isAllowed = section === "nodeOptions" ? info?.inVariable : info?.section === section;
    if (!isAllowed) refuse(`Unknown or not allowed option ${key} for namespace ${section}`);
    if (seen.has(name)) refuse(`Option ${name} is already defined`);
    seen.add(name);
    options.push(...written(name, info.type, value));
  }
}

// an option of a config file as it'd be on a command line
function written(name, type, value) {
  const check = (isRight) => {
    if (!isRight) refuse(`Invalid value for ${name}`);
  };
  switch (type) {
    case types.kBoolean:
      check(typeof value === "boolean");
      return [value ? name : `--no-${name.slice(2)}`];
    case types.kStringList:
      check([value].flat().every((item) => typeof item === "string"));
      return [value].flat().map((item) => `${name}=${item}`);
    case types.kString:
      check(typeof value === "string");
      break;
    case types.kInteger:
      check(Number.isInteger(value));
      break;
    case types.kUInteger:
    case types.kHostPort:
      check(Number.isInteger(value) && value >= 0);
      break;
    case types.kNoOp:
      return refuse(`No-op flag ${name} is currently not supported`);
    case types.kV8Option:
      return refuse(`V8 flag ${name} is currently not supported`);
  }
  return [`${name}=${value}`];
}

const types = {
  kNoOp: 0,
  kV8Option: 1,
  kBoolean: 2,
  kInteger: 3,
  kUInteger: 4,
  kString: 5,
  kHostPort: 6,
  kStringList: 7,
};

let every;
function everyOption() {
  if (every !== undefined) return every;
  const [options, aliases] = native.everyOption();
  const byName = { __proto__: null };
  for (const [name, type, isOnAtFirst, inVariable, section, help] of options) {
    byName[name] = { type, isOnAtFirst, inVariable, section, help };
  }
  return (every = { byName, aliases });
}

// what an option is, or undefined for what node doesn't know
function getOptionValue(name) {
  if (given === undefined) settle();
  if (name in values) return values[name];
  return (values[name] = firstValue(name));
}

function firstValue(name) {
  if (name.startsWith("--no-")) {
    const value = getOptionValue(`--${name.slice(5)}`);
    return typeof value === "boolean" ? !value : undefined;
  }
  if (name === "--abort-on-uncaught-exception") return hasForEngine(name);
  return native.describe(name)?.[1];
}

// whether an option that only V8 knows was given
function hasForEngine(name) {
  if (given === undefined) settle();
  return engine[name] ?? false;
}

// the options that were given, as they'd be written on a command line
function asFlags() {
  const { byName } = everyOption();
  return Object.keys(byName).flatMap((name) => {
    const { type, isOnAtFirst, section } = byName[name];
    const value = getOptionValue(name);
    if (name[0] === "[" || value === undefined || value === "") return [];
    if (section === "bench" && !getOptionValue("--experimental-bench")) return [];
    if (name === "--force-fips" && value) {
      return [`${name}=${getOptionValue("[force_fips_crypto_policy]")}`];
    }
    if (type === types.kBoolean) {
      if (value === isOnAtFirst) return [];
      return [value ? name : `--no-${name.slice(2)}`];
    }
    if (type === types.kHostPort) return [`${name}=${value.host}:${value.port}`];
    return [value].flat().map((item) => `${name}=${item}`);
  });
}

const environmentTypes = { __proto__: null, 2: "boolean", 3: "number", 4: "number", 5: "string", 6: "number", 7: "array" };
function inputTypes(isWanted) {
  const { byName } = everyOption();
  const found = {};
  for (const name of Object.keys(byName)) {
    const type = environmentTypes[byName[name].type];
    if (name[0] === "[" || type === undefined || !isWanted(byName[name])) continue;
    found[name] = { __proto__: null, type, description: byName[name].help };
  }
  return found;
}

// what node's own files ask its c++ side
const binding = {
  types,
  envSettings: { kAllowedInEnvvar: 0, kDisallowedInEnvvar: 1 },
  getCLIOptionsValues() {
    const all = { __proto__: null };
    for (const name of Object.keys(everyOption().byName)) {
      all[name] = getOptionValue(name);
      if (typeof all[name] === "boolean") all[`--no${name.slice(1)}`] = !all[name];
    }
    return all;
  },
  getCLIOptionsInfo() {
    const { byName, aliases } = everyOption();
    // there's no inspector here, and no ICU
    const isHere = ([name]) => !/^--(inspect|debug-port|icu-data-dir)/.test(name);
    const options = Object.keys(byName).map((name) => {
      const { type, isOnAtFirst, inVariable, help } = byName[name];
      const info = {
        __proto__: null,
        helpText: help,
        envVarSettings: inVariable ? 0 : 1,
        type,
        defaultIsTrue: isOnAtFirst,
      };
      return [name, info];
    });
    return { options: new Map(options.filter(isHere)), aliases: new Map(aliases.filter(isHere)) };
  },
  getOptionsAsFlags: asFlags,
  getEmbedderOptions: () => ({
    shouldNotRegisterESMLoader: false,
    noGlobalSearchPaths: false,
    noBrowserGlobals: false,
    hasEmbedderPreload: false,
  }),
  getEnvOptionsInputType: () => inputTypes(({ inVariable }) => inVariable),
  getNamespaceOptionsInputType: () =>
    new Map(sections.map((name) => [name, inputTypes(({ section }) => section === name)])),
  parseNodeOptionsEnvVar(text) {
    const words = native.wordsOf(text);
    if (typeof words === "string") throw new Error(words);
    return words;
  },
};

module.exports = {
  setHome(ours) {
    home = ours;
  },
  getOptionValue,
  hasForEngine,
  parseEnv,
  binding,
  // what's wrong with how the program was started
  get notes() {
    return notes;
  },
  get problems() {
    getOptionValue("--test");
    return problems;
  },
};
