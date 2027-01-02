//// node's own list of options, written out from what node 26.11.1 says of itself

import gleam/option.{type Option, None, Some}

/// what an option holds, and what it takes
pub type Value {
  Ignored
  /// one for V8, which has nothing to do here
  ForEngine
  Switch(Bool)
  Number(Int)
  Natural(Int)
  Words(String)
  Several(List(String))
  Address(host: String, port: Int)
}

pub type Reach {
  WholeProgram
  EachThread
}

pub type Info {
  Info(
    default: Value,
    reach: Reach,
    /// whether NODE_OPTIONS may have it
    in_variable: Bool,
    /// the part of a config file that it may be in
    section: String,
    help: String,
  )
}

pub fn find(name: String) -> Option(Info) {
  case name {
    "--abort-on-uncaught-exception" ->
      Some(Info(
        ForEngine,
        EachThread,
        True,
        "",
        "aborting instead of exiting causes a core file to be generated for analysis",
      ))
    "--addons" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "disable loading native addons",
      ))
    "--allow-addons" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "permission",
        "allow use of addons when any permissions are set",
      ))
    "--allow-child-process" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "permission",
        "allow use of child process when any permissions are set",
      ))
    "--allow-ffi" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "permission",
        "allow use of FFI when any permissions are set",
      ))
    "--allow-fs-read" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "permission",
        "allow permissions to read the filesystem",
      ))
    "--allow-fs-vfs" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "permission",
        "allow mounting a virtual file system when any permissions are set",
      ))
    "--allow-fs-write" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "permission",
        "allow permissions to write in the filesystem",
      ))
    "--allow-inspector" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "permission",
        "allow use of inspector when any permissions are set",
      ))
    "--allow-net" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "permission",
        "allow use of network when any permissions are set",
      ))
    "--allow-openssl-store" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "permission",
        "allow use of OpenSSL STORE loaders when any permissions are set",
      ))
    "--allow-wasi" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "permission",
        "allow wasi when any permissions are set",
      ))
    "--allow-worker" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "permission",
        "allow worker threads when any permissions are set",
      ))
    "--async-context-frame" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "Improve AsyncLocalStorage performance with AsyncContextFrame",
      ))
    "--bench" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "bench",
        "launch benchmark runner on startup",
      ))
    "--bench-isolation" ->
      Some(Info(
        Words("process"),
        EachThread,
        True,
        "bench",
        "configures the type of benchmark isolation used in the benchmark runner",
      ))
    "--bench-name-pattern" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "bench",
        "run benchmarks whose name matches this regular expression",
      ))
    "--bench-reporter" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "bench",
        "report benchmark output using the given reporter",
      ))
    "--bench-reporter-destination" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "bench",
        "report the given benchmark reporter to the given destination",
      ))
    "--bench-samples" ->
      Some(Info(
        Natural(0),
        EachThread,
        True,
        "bench",
        "specify the number of measured benchmark samples",
      ))
    "--bench-warmup" ->
      Some(Info(
        Natural(0),
        EachThread,
        True,
        "bench",
        "specify the number of unreported benchmark warmup samples",
      ))
    "--build-sea" ->
      Some(Info(
        Words(""),
        WholeProgram,
        False,
        "",
        "Build a Node.js single executable application",
      ))
    "--build-snapshot" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "",
        "Generate a snapshot blob when the process exits.",
      ))
    "--build-snapshot-config" ->
      Some(Info(
        Words(""),
        EachThread,
        False,
        "",
        "Generate a snapshot blob when the process exits using aJSON configuration in the specified path.",
      ))
    "--check" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "",
        "syntax check script without executing",
      ))
    "--completion-bash" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        False,
        "",
        "print source-able bash completion script",
      ))
    "--conditions" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "",
        "additional user conditions for conditional exports and imports",
      ))
    "--cpu-prof" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "Start the V8 CPU profiler on start up, and write the CPU profile to disk before exit. If --cpu-prof-dir is not specified, write the profile to the current working directory.",
      ))
    "--cpu-prof-dir" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "Directory where the V8 profiles generated by --cpu-prof will be placed. Does not affect --prof.",
      ))
    "--cpu-prof-interval" ->
      Some(Info(
        Natural(1000),
        EachThread,
        True,
        "",
        "specified sampling interval in microseconds for the V8 CPU profile generated with --cpu-prof. (default: 1000)",
      ))
    "--cpu-prof-name" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "specified file name of the V8 CPU profile generated with --cpu-prof",
      ))
    "--debug" -> Some(Info(Switch(False), EachThread, False, "", ""))
    "--debug-arraybuffer-allocations" ->
      Some(Info(Switch(False), WholeProgram, True, "", ""))
    "--debug-brk" -> Some(Info(Switch(False), EachThread, False, "", ""))
    "--deprecation" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "silence deprecation warnings",
      ))
    "--diagnostic-dir" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "set dir for all output files (default: current working directory)",
      ))
    "--disable-proto" ->
      Some(Info(
        Words(""),
        WholeProgram,
        True,
        "",
        "disable Object.prototype.__proto__",
      ))
    "--disable-sigusr1" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "Disable inspector thread to be listening for SIGUSR1 signal",
      ))
    "--disable-warning" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "",
        "silence specific process warnings",
      ))
    "--disable-wasm-trap-handler" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        True,
        "",
        "Disable trap-handler-based WebAssembly bound checks. V8 will insert inline bound checks when compiling WebAssembly which may slow down performance.",
      ))
    "--disallow-code-generation-from-strings" ->
      Some(Info(ForEngine, EachThread, True, "", "disallow eval and friends"))
    "--dns-result-order" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "set default value of verbatim in dns.lookup. Options are 'ipv4first' (IPv4 addresses are placed before IPv6 addresses) 'ipv6first' (IPv6 addresses are placed before IPv4 addresses) 'verbatim' (addresses are in the order the DNS resolver returned)",
      ))
    "--enable-etw-stack-walking" ->
      Some(Info(
        ForEngine,
        EachThread,
        True,
        "",
        "provides heap data to ETW Windows native tracing",
      ))
    "--enable-fips" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        True,
        "",
        "enable FIPS crypto at startup",
      ))
    "--enable-fips-indicator-events" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        True,
        "",
        "publish FIPS indicator results to the crypto.fips.indicator diagnostics channel",
      ))
    "--enable-source-maps" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "Source Map V3 support for stack traces",
      ))
    "--entry-url" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "Treat the entrypoint as a URL",
      ))
    "--env-file" ->
      Some(Info(
        Several([]),
        EachThread,
        False,
        "",
        "set environment variables from supplied file",
      ))
    "--env-file-if-exists" ->
      Some(Info(
        Several([]),
        EachThread,
        False,
        "",
        "set environment variables from supplied file",
      ))
    "--eval" -> Some(Info(Words(""), EachThread, False, "", "evaluate script"))
    "--experimental-abortcontroller" ->
      Some(Info(Ignored, EachThread, True, "", ""))
    "--experimental-addon-modules" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "experimental import support for addons",
      ))
    "--experimental-bench" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "experimental node:bench module and benchmark runner",
      ))
    "--experimental-config-file" ->
      Some(Info(Words(""), EachThread, False, "", "set config file path"))
    "--experimental-detect-module" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "when ambiguous modules fail to evaluate because they contain ES module syntax, try again to evaluate them as ES modules",
      ))
    "--experimental-dtls" -> Some(Info(Ignored, EachThread, True, "", ""))
    "--experimental-eventsource" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "experimental EventSource API",
      ))
    "--experimental-fetch" -> Some(Info(Ignored, EachThread, True, "", ""))
    "--experimental-ffi" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "experimental node:ffi module",
      ))
    "--experimental-global-customevent" ->
      Some(Info(Ignored, EachThread, True, "", ""))
    "--experimental-global-navigator" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "expose experimental Navigator API on the global scope",
      ))
    "--experimental-global-webcrypto" ->
      Some(Info(Ignored, EachThread, True, "", ""))
    "--experimental-import-meta-resolve" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "experimental ES Module import.meta.resolve() parentURL support",
      ))
    "--experimental-import-text" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "experimental support for importing source as text with import attributes",
      ))
    "--experimental-inspector-network-resource" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "",
        "experimental load network resources via the inspector",
      ))
    "--experimental-json-modules" ->
      Some(Info(Ignored, EachThread, True, "", ""))
    "--experimental-loader" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "",
        "use the specified module as a custom loader",
      ))
    "--experimental-modules" -> Some(Info(Ignored, EachThread, True, "", ""))
    "--experimental-network-inspection" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "",
        "experimental network inspection support",
      ))
    "--experimental-package-map" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "use the specified file for package map resolution",
      ))
    "--experimental-print-required-tla" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "Print pending top-level await. If --require-module is true, evaluate asynchronous graphs loaded by `require()` but do not run the microtasks, in order to find and print top-level await in the graph",
      ))
    "--experimental-quic" -> Some(Info(Ignored, EachThread, True, "", ""))
    "--experimental-repl-await" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "experimental await keyword support in REPL",
      ))
    "--experimental-report" -> Some(Info(Ignored, EachThread, True, "", ""))
    "--experimental-require-module" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "Legacy alias for --require-module",
      ))
    "--experimental-sea-config" ->
      Some(Info(
        Words(""),
        WholeProgram,
        False,
        "",
        "Generate a blob that can be embedded into the single executable application",
      ))
    "--experimental-shadow-realm" ->
      Some(Info(Switch(False), EachThread, True, "", ""))
    "--experimental-specifier-resolution" ->
      Some(Info(Ignored, EachThread, True, "", ""))
    "--experimental-sqlite" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "experimental node:sqlite module",
      ))
    "--experimental-storage-inspection" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "",
        "experimental storage inspection support",
      ))
    "--experimental-stream-iter" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "experimental iterable streams API (node:stream/iter)",
      ))
    "--experimental-test-coverage" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "test",
        "enable code coverage in the test runner",
      ))
    "--experimental-test-module-mocks" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "test",
        "enable module mocking in the test runner",
      ))
    "--experimental-test-snapshots" ->
      Some(Info(Ignored, EachThread, False, "", ""))
    "--experimental-test-tag-filter" ->
      Some(Info(
        Several([]),
        EachThread,
        False,
        "test",
        "run tests matching the given tag filter expression",
      ))
    "--experimental-top-level-await" ->
      Some(Info(Ignored, EachThread, True, "", ""))
    "--experimental-vfs" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "experimental node:vfs module",
      ))
    "--experimental-vm-modules" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "experimental ES Module support in vm module",
      ))
    "--experimental-wasi-unstable-preview1" ->
      Some(Info(Ignored, EachThread, True, "", ""))
    "--experimental-wasm-modules" ->
      Some(Info(Ignored, EachThread, True, "", ""))
    "--experimental-web-worker" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "experimental Web Worker API",
      ))
    "--experimental-websocket" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "experimental WebSocket API",
      ))
    "--experimental-webstorage" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "experimental Web Storage API",
      ))
    "--experimental-worker" -> Some(Info(Ignored, EachThread, True, "", ""))
    "--experimental-worker-inspection" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "",
        "experimental worker inspection support",
      ))
    "--expose-gc" ->
      Some(Info(ForEngine, EachThread, True, "", "expose gc extension"))
    "--expose-internals" -> Some(Info(Switch(False), EachThread, False, "", ""))
    "--extra-info-on-fatal-exception" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "hide extra information on fatal exception that causes exit",
      ))
    "--force-async-hooks-checks" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "disable checks for async_hooks",
      ))
    "--force-context-aware" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "disable loading non-context-aware addons",
      ))
    "--force-fips" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        True,
        "",
        "force FIPS crypto (optional mode: provider or strict)",
      ))
    "--force-node-api-uncaught-exceptions-policy" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "enforces 'uncaughtException' event on Node API asynchronous callbacks",
      ))
    "--frozen-intrinsics" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "experimental frozen intrinsics support",
      ))
    "--global-search-paths" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "disable global module search paths",
      ))
    "--harmony-shadow-realm" -> Some(Info(ForEngine, EachThread, False, "", ""))
    "--heap-prof" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "Start the V8 heap profiler on start up, and write the heap profile to disk before exit. If --heap-prof-dir is not specified, write the profile to the current working directory.",
      ))
    "--heap-prof-dir" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "Directory where the V8 heap profiles generated by --heap-prof will be placed.",
      ))
    "--heap-prof-interval" ->
      Some(Info(
        Natural(524_288),
        EachThread,
        True,
        "",
        "specified sampling interval in bytes for the V8 heap profile generated with --heap-prof. (default: 512 * 1024)",
      ))
    "--heap-prof-name" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "specified file name of the V8 heap profile generated with --heap-prof",
      ))
    "--heapsnapshot-near-heap-limit" ->
      Some(Info(
        Number(0),
        EachThread,
        True,
        "",
        "Generate heap snapshots whenever V8 is approaching the heap limit. No more than the specified number of heap snapshots will be generated.",
      ))
    "--heapsnapshot-signal" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "Generate heap snapshot on specified signal",
      ))
    "--help" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        False,
        "",
        "print node command line options",
      ))
    "--http-parser" -> Some(Info(Ignored, EachThread, True, "", ""))
    "--icu-data-dir" ->
      Some(Info(
        Words(""),
        WholeProgram,
        True,
        "",
        "set ICU data load path to dir (overrides NODE_ICU_DATA) (note: linked-in ICU data is present)",
      ))
    "--import" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "",
        "ES module to preload (option can be repeated)",
      ))
    "--input-type" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "set module type for string input",
      ))
    "--insecure-http-parser" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "use an insecure HTTP parser that accepts invalid HTTP headers",
      ))
    "--inspect" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "activate inspector on host:port (default: 127.0.0.1:9229)",
      ))
    "--inspect-brk" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "activate inspector on host:port and break at start of user script",
      ))
    "--inspect-brk-node" -> Some(Info(Switch(False), EachThread, False, "", ""))
    "--inspect-port" ->
      Some(Info(
        Address("127.0.0.1", 9229),
        EachThread,
        True,
        "",
        "set host:port for inspector",
      ))
    "--inspect-publish-uid" ->
      Some(Info(
        Words("stderr,http"),
        EachThread,
        True,
        "",
        "comma separated list of destinations for inspector uid(default: stderr,http)",
      ))
    "--inspect-wait" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "activate inspector on host:port and wait for debugger to be attached",
      ))
    "--interactive" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "",
        "always enter the REPL even if stdin does not appear to be a terminal",
      ))
    "--interpreted-frames-native-stack" ->
      Some(Info(
        ForEngine,
        EachThread,
        True,
        "",
        "help system profilers to translate JavaScript interpreted frames",
      ))
    "--jitless" ->
      Some(Info(
        ForEngine,
        EachThread,
        True,
        "",
        "disable runtime allocation of executable memory",
      ))
    "--localstorage-file" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "file used to persist localStorage data",
      ))
    "--max-heap-size" -> Some(Info(ForEngine, EachThread, True, "", ""))
    "--max-http-header-size" ->
      Some(Info(
        Natural(16_384),
        EachThread,
        True,
        "",
        "set the maximum size of HTTP headers (default: 16384 (16KB))",
      ))
    "--max-old-space-size" -> Some(Info(ForEngine, EachThread, True, "", ""))
    "--max-old-space-size-percentage" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "set V8's max old space size as a percentage of available memory (e.g., '50%'). Takes precedence over --max-old-space-size.",
      ))
    "--max-semi-space-size" -> Some(Info(ForEngine, EachThread, True, "", ""))
    "--napi-modules" -> Some(Info(Ignored, EachThread, True, "", ""))
    "--network-family-autoselection" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "Disable network address family autodetection algorithm",
      ))
    "--network-family-autoselection-attempt-timeout" ->
      Some(Info(
        Natural(500),
        EachThread,
        True,
        "",
        "Sets the default value for the network family autoselection attempt timeout.",
      ))
    "--node-memory-debug" ->
      Some(Info(
        Ignored,
        WholeProgram,
        True,
        "",
        "Run with extra debug checks for memory leaks in Node.js itself",
      ))
    "--node-snapshot" -> Some(Info(Switch(False), WholeProgram, True, "", ""))
    "--openssl-config" ->
      Some(Info(
        Words(""),
        WholeProgram,
        True,
        "",
        "load OpenSSL configuration from the specified file (overrides OPENSSL_CONF)",
      ))
    "--openssl-legacy-provider" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        True,
        "",
        "enable OpenSSL 3.0 legacy provider",
      ))
    "--openssl-shared-config" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        True,
        "",
        "enable OpenSSL shared configuration",
      ))
    "--pending-deprecation" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "emit pending deprecation warnings",
      ))
    "--perf-basic-prof" -> Some(Info(ForEngine, EachThread, True, "", ""))
    "--perf-basic-prof-only-functions" ->
      Some(Info(ForEngine, EachThread, True, "", ""))
    "--perf-prof" -> Some(Info(ForEngine, EachThread, True, "", ""))
    "--perf-prof-unwinding-info" ->
      Some(Info(ForEngine, EachThread, True, "", ""))
    "--permission" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "permission",
        "enable the permission system",
      ))
    "--permission-audit" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "enable audit only for the permission system",
      ))
    "--preserve-symlinks" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "preserve symbolic links when resolving",
      ))
    "--preserve-symlinks-main" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "preserve symbolic links when resolving the main module",
      ))
    "--print" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "",
        "evaluate script and print result",
      ))
    "--process-timeout" ->
      Some(Info(
        Words(""),
        WholeProgram,
        False,
        "",
        "print why the process is still running and exit with code 124 if it has not exited after the given duration (e.g. 30s)",
      ))
    "--prof" ->
      Some(Info(
        ForEngine,
        EachThread,
        False,
        "",
        "Generate V8 profiler output.",
      ))
    "--prof-process" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "",
        "process V8 profiler output generated using --prof",
      ))
    "--redirect-warnings" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "write warnings to file instead of stderr",
      ))
    "--report-compact" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        True,
        "",
        "output compact single-line JSON",
      ))
    "--report-dir" ->
      Some(Info(
        Words(""),
        WholeProgram,
        True,
        "",
        "define custom report pathname. (default: current working directory)",
      ))
    "--report-exclude-env" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "Exclude environment variables when generating report (default: false)",
      ))
    "--report-exclude-network" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "exclude network interface diagnostics. (default: false)",
      ))
    "--report-filename" ->
      Some(Info(
        Words(""),
        WholeProgram,
        True,
        "",
        "define custom report file name. (default: YYYYMMDD.HHMMSS.PID.SEQUENCE#.txt)",
      ))
    "--report-on-fatalerror" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        True,
        "",
        "generate diagnostic report on fatal (internal) errors",
      ))
    "--report-on-process-timeout" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        False,
        "",
        "generate diagnostic report when --process-timeout expires",
      ))
    "--report-on-signal" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "generate diagnostic report upon receiving signals",
      ))
    "--report-signal" ->
      Some(Info(
        Words("SIGUSR2"),
        EachThread,
        True,
        "",
        "causes diagnostic report to be produced on provided signal, unsupported in Windows. (default: SIGUSR2)",
      ))
    "--report-uncaught-exception" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "generate diagnostic report on uncaught exceptions",
      ))
    "--require" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "",
        "CommonJS module to preload (option can be repeated)",
      ))
    "--require-module" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "Allow loading synchronous ES Modules in require().",
      ))
    "--run" ->
      Some(Info(
        Words(""),
        WholeProgram,
        False,
        "",
        "Run a script specified in package.json",
      ))
    "--secure-heap" ->
      Some(Info(
        Number(0),
        WholeProgram,
        True,
        "",
        "total size of the OpenSSL secure heap",
      ))
    "--secure-heap-min" ->
      Some(Info(
        Number(2),
        WholeProgram,
        True,
        "",
        "minimum allocation size from the OpenSSL secure heap",
      ))
    "--security-revert" -> Some(Info(Several([]), WholeProgram, False, "", ""))
    "--snapshot-blob" ->
      Some(Info(
        Words(""),
        WholeProgram,
        True,
        "",
        "Path to the snapshot blob that's either the result of snapshotbuilding, or the blob that is used to restore the application state",
      ))
    "--stack-trace-limit" -> Some(Info(Number(10), EachThread, True, "", ""))
    // nothing here strips them
    "--strip-types" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "Type-stripping for TypeScript files.",
      ))
    "--test" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "test",
        "launch test runner on startup",
      ))
    "--test-concurrency" ->
      Some(Info(
        Natural(0),
        EachThread,
        False,
        "test",
        "specify test runner concurrency",
      ))
    "--test-coverage-branches" ->
      Some(Info(
        Natural(0),
        EachThread,
        True,
        "test",
        "the branch coverage minimum threshold",
      ))
    "--test-coverage-exclude" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "test",
        "exclude files from coverage report that match this glob pattern",
      ))
    "--test-coverage-functions" ->
      Some(Info(
        Natural(0),
        EachThread,
        True,
        "test",
        "the function coverage minimum threshold",
      ))
    "--test-coverage-include" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "test",
        "include files in coverage report that match this glob pattern",
      ))
    "--test-coverage-include-all" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "test",
        "include source files that were never loaded in the coverage report",
      ))
    "--test-coverage-lines" ->
      Some(Info(
        Natural(0),
        EachThread,
        True,
        "test",
        "the line coverage minimum threshold",
      ))
    "--test-force-exit" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "test",
        "force test runner to exit upon completion",
      ))
    "--test-global-setup" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "test",
        "specifies the path to the global setup file",
      ))
    "--test-isolation" ->
      Some(Info(
        Words("process"),
        EachThread,
        True,
        "test",
        "configures the type of test isolation used in the test runner",
      ))
    "--test-name-pattern" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "test",
        "run tests whose name matches this regular expression",
      ))
    "--test-only" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "test",
        "run tests with 'only' option set",
      ))
    "--test-random-seed" ->
      Some(Info(
        Natural(0),
        EachThread,
        True,
        "test",
        "seed used to randomize test execution order",
      ))
    "--test-randomize" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "test",
        "run tests in a random order",
      ))
    "--test-reporter" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "test",
        "report test output using the given reporter",
      ))
    "--test-reporter-destination" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "test",
        "report given reporter to the given destination",
      ))
    "--test-rerun-failures" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "test",
        "specifies the path to the rerun state file",
      ))
    "--test-shard" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "test",
        "run test at specific shard",
      ))
    "--test-skip-pattern" ->
      Some(Info(
        Several([]),
        EachThread,
        True,
        "test",
        "run tests whose name do not match this regular expression",
      ))
    "--test-timeout" ->
      Some(Info(
        Natural(0),
        EachThread,
        False,
        "test",
        "specify test runner timeout",
      ))
    "--test-udp-no-try-send" ->
      Some(Info(Switch(False), EachThread, False, "", ""))
    "--test-update-snapshots" ->
      Some(Info(
        Switch(False),
        EachThread,
        False,
        "test",
        "regenerate test snapshots",
      ))
    "--throw-deprecation" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "throw an exception on deprecations",
      ))
    "--title" ->
      Some(Info(
        Words(""),
        WholeProgram,
        True,
        "",
        "the process title to use on startup",
      ))
    "--tls-cipher-list" ->
      Some(Info(
        Words(
          "TLS_AES_256_GCM_SHA384:TLS_CHACHA20_POLY1305_SHA256:TLS_AES_128_GCM_SHA256:ECDHE-RSA-AES128-GCM-SHA256:ECDHE-ECDSA-AES128-GCM-SHA256:ECDHE-RSA-AES256-GCM-SHA384:ECDHE-ECDSA-AES256-GCM-SHA384:DHE-RSA-AES128-GCM-SHA256:ECDHE-RSA-AES128-SHA256:DHE-RSA-AES128-SHA256:ECDHE-RSA-AES256-SHA384:DHE-RSA-AES256-SHA384:ECDHE-RSA-AES256-SHA256:DHE-RSA-AES256-SHA256:HIGH:!aNULL:!eNULL:!EXPORT:!DES:!RC4:!MD5:!PSK:!SRP:!CAMELLIA",
        ),
        WholeProgram,
        True,
        "",
        "use an alternative default TLS cipher list",
      ))
    "--tls-keylog" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "log TLS decryption keys to named file for traffic analysis",
      ))
    "--tls-max-v1.2" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "set default TLS maximum to TLSv1.2 (default: TLSv1.3)",
      ))
    "--tls-max-v1.3" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "set default TLS maximum to TLSv1.3 (default: TLSv1.3)",
      ))
    "--tls-min-v1.0" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "set default TLS minimum to TLSv1.0 (default: TLSv1.2)",
      ))
    "--tls-min-v1.1" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "set default TLS minimum to TLSv1.1 (default: TLSv1.2)",
      ))
    "--tls-min-v1.2" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "set default TLS minimum to TLSv1.2 (default: TLSv1.2)",
      ))
    "--tls-min-v1.3" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "set default TLS minimum to TLSv1.3 (default: TLSv1.2)",
      ))
    "--trace-deprecation" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "show stack traces on deprecations",
      ))
    "--trace-env" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "Print accesses to the environment variables",
      ))
    "--trace-env-js-stack" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "Print accesses to the environment variables and the JavaScript stack trace",
      ))
    "--trace-env-native-stack" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "Print accesses to the environment variables and the native stack trace",
      ))
    "--trace-event-categories" ->
      Some(Info(
        Words(""),
        WholeProgram,
        True,
        "",
        "comma separated list of trace event categories to record",
      ))
    "--trace-event-file-pattern" ->
      Some(Info(
        Words("node_trace.${rotation}.log"),
        WholeProgram,
        True,
        "",
        "Template string specifying the filepath for the trace-events data, it supports ${rotation} and ${pid}.",
      ))
    "--trace-exit" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "show stack trace when an environment exits",
      ))
    "--trace-promises" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "show stack traces on promise initialization and resolution",
      ))
    "--trace-require-module" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "Print access to require(esm). Options are 'all' (print all usage) and 'no-node-modules' (excluding usage from the node_modules folder)",
      ))
    "--trace-sigint" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        True,
        "",
        "enable printing JavaScript stacktrace on SIGINT",
      ))
    "--trace-sync-io" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "show stack trace when use of sync IO is detected after the first tick",
      ))
    "--trace-tls" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "prints TLS packet trace information to stderr",
      ))
    "--trace-uncaught" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "show stack traces for the `throw` behind uncaught exceptions",
      ))
    "--trace-warnings" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "show stack traces on process warnings",
      ))
    "--track-heap-objects" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "track heap object allocations for heap snapshots",
      ))
    "--unhandled-rejections" ->
      Some(Info(
        Words(""),
        EachThread,
        True,
        "",
        "define unhandled rejections behavior. Options are 'strict' (always raise an error), 'throw' (raise an error unless 'unhandledRejection' hook is set), 'warn' (log a warning), 'none' (silence warnings), 'warn-with-error-code' (log a warning and set exit code 1 unless 'unhandledRejection' hook is set). (default: throw)",
      ))
    "--use-bundled-ca" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        True,
        "",
        "use bundled CA store (default)",
      ))
    "--use-env-proxy" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "",
        "parse proxy settings from HTTP_PROXY/HTTPS_PROXY/NO_PROXYenvironment variables and apply the setting in global HTTP/HTTPS clients",
      ))
    "--use-largepages" ->
      Some(Info(
        Words("off"),
        WholeProgram,
        True,
        "",
        "This option is no longer supported and a no-op. It still accepts these values for compatibility: 'off' (default), 'on' (report a warning to stderr), or 'silent' (same as 'off').",
      ))
    "--use-openssl-ca" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        True,
        "",
        "use OpenSSL's default CA store",
      ))
    "--use-system-ca" ->
      Some(Info(Switch(False), EachThread, True, "", "use system's CA store"))
    "--v8-options" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        False,
        "",
        "print V8 command line options",
      ))
    "--v8-pool-size" ->
      Some(Info(Number(4), WholeProgram, True, "", "set V8's thread pool size"))
    "--verify-base-objects" ->
      Some(Info(Switch(False), EachThread, True, "", ""))
    "--version" ->
      Some(Info(Switch(False), WholeProgram, False, "", "print Node.js version"))
    "--vfs-load" ->
      Some(Info(
        Words(""),
        EachThread,
        False,
        "",
        "mount a directory or archive as a virtual file system and run the entry point and module resolution against it instead of the real file system (may be given once; requires --experimental-vfs)",
      ))
    "--warnings" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "silence all process warnings",
      ))
    "--watch" ->
      Some(Info(Switch(False), EachThread, True, "watch", "run in watch mode"))
    "--watch-kill-signal" ->
      Some(Info(
        Words("SIGTERM"),
        EachThread,
        True,
        "watch",
        "kill signal to send to the process on watch mode restarts(default: SIGTERM)",
      ))
    "--watch-path" ->
      Some(Info(Several([]), EachThread, True, "watch", "path to watch"))
    "--watch-preserve-output" ->
      Some(Info(
        Switch(False),
        EachThread,
        True,
        "watch",
        "preserve outputs on watch mode restart",
      ))
    "--worker-snapshot" ->
      Some(Info(
        Switch(True),
        EachThread,
        True,
        "",
        "start worker threads from the bootstrapped context in the built-in startup snapshot",
      ))
    "--zero-fill-buffers" ->
      Some(Info(
        Switch(False),
        WholeProgram,
        True,
        "",
        "automatically zero-fill all newly allocated Buffer instances",
      ))
    "[force_fips_crypto_policy]" ->
      Some(Info(Words("provider"), WholeProgram, True, "", ""))
    "[has_bench_options]" ->
      Some(Info(Switch(False), EachThread, False, "", ""))
    "[has_bench_samples]" ->
      Some(Info(Switch(False), EachThread, False, "", ""))
    "[has_bench_warmup]" -> Some(Info(Switch(False), EachThread, False, "", ""))
    "[has_env_file_string]" ->
      Some(Info(Switch(False), EachThread, False, "", ""))
    "[has_eval_string]" -> Some(Info(Switch(False), EachThread, False, "", ""))
    "[has_test_random_seed]" ->
      Some(Info(Switch(False), EachThread, False, "", ""))
    "[ssl_openssl_cert_store]" ->
      Some(Info(Switch(False), WholeProgram, False, "", ""))
    "[vfs_load_set]" -> Some(Info(Switch(False), EachThread, False, "", ""))
    _ -> None
  }
}

pub const names = [
  "--abort-on-uncaught-exception",
  "--addons",
  "--allow-addons",
  "--allow-child-process",
  "--allow-ffi",
  "--allow-fs-read",
  "--allow-fs-vfs",
  "--allow-fs-write",
  "--allow-inspector",
  "--allow-net",
  "--allow-openssl-store",
  "--allow-wasi",
  "--allow-worker",
  "--async-context-frame",
  "--bench",
  "--bench-isolation",
  "--bench-name-pattern",
  "--bench-reporter",
  "--bench-reporter-destination",
  "--bench-samples",
  "--bench-warmup",
  "--build-sea",
  "--build-snapshot",
  "--build-snapshot-config",
  "--check",
  "--completion-bash",
  "--conditions",
  "--cpu-prof",
  "--cpu-prof-dir",
  "--cpu-prof-interval",
  "--cpu-prof-name",
  "--debug",
  "--debug-arraybuffer-allocations",
  "--debug-brk",
  "--deprecation",
  "--diagnostic-dir",
  "--disable-proto",
  "--disable-sigusr1",
  "--disable-warning",
  "--disable-wasm-trap-handler",
  "--disallow-code-generation-from-strings",
  "--dns-result-order",
  "--enable-etw-stack-walking",
  "--enable-fips",
  "--enable-fips-indicator-events",
  "--enable-source-maps",
  "--entry-url",
  "--env-file",
  "--env-file-if-exists",
  "--eval",
  "--experimental-abortcontroller",
  "--experimental-addon-modules",
  "--experimental-bench",
  "--experimental-config-file",
  "--experimental-detect-module",
  "--experimental-dtls",
  "--experimental-eventsource",
  "--experimental-fetch",
  "--experimental-ffi",
  "--experimental-global-customevent",
  "--experimental-global-navigator",
  "--experimental-global-webcrypto",
  "--experimental-import-meta-resolve",
  "--experimental-import-text",
  "--experimental-inspector-network-resource",
  "--experimental-json-modules",
  "--experimental-loader",
  "--experimental-modules",
  "--experimental-network-inspection",
  "--experimental-package-map",
  "--experimental-print-required-tla",
  "--experimental-quic",
  "--experimental-repl-await",
  "--experimental-report",
  "--experimental-require-module",
  "--experimental-sea-config",
  "--experimental-shadow-realm",
  "--experimental-specifier-resolution",
  "--experimental-sqlite",
  "--experimental-storage-inspection",
  "--experimental-stream-iter",
  "--experimental-test-coverage",
  "--experimental-test-module-mocks",
  "--experimental-test-snapshots",
  "--experimental-test-tag-filter",
  "--experimental-top-level-await",
  "--experimental-vfs",
  "--experimental-vm-modules",
  "--experimental-wasi-unstable-preview1",
  "--experimental-wasm-modules",
  "--experimental-web-worker",
  "--experimental-websocket",
  "--experimental-webstorage",
  "--experimental-worker",
  "--experimental-worker-inspection",
  "--expose-gc",
  "--expose-internals",
  "--extra-info-on-fatal-exception",
  "--force-async-hooks-checks",
  "--force-context-aware",
  "--force-fips",
  "--force-node-api-uncaught-exceptions-policy",
  "--frozen-intrinsics",
  "--global-search-paths",
  "--harmony-shadow-realm",
  "--heap-prof",
  "--heap-prof-dir",
  "--heap-prof-interval",
  "--heap-prof-name",
  "--heapsnapshot-near-heap-limit",
  "--heapsnapshot-signal",
  "--help",
  "--http-parser",
  "--icu-data-dir",
  "--import",
  "--input-type",
  "--insecure-http-parser",
  "--inspect",
  "--inspect-brk",
  "--inspect-brk-node",
  "--inspect-port",
  "--inspect-publish-uid",
  "--inspect-wait",
  "--interactive",
  "--interpreted-frames-native-stack",
  "--jitless",
  "--localstorage-file",
  "--max-heap-size",
  "--max-http-header-size",
  "--max-old-space-size",
  "--max-old-space-size-percentage",
  "--max-semi-space-size",
  "--napi-modules",
  "--network-family-autoselection",
  "--network-family-autoselection-attempt-timeout",
  "--node-memory-debug",
  "--node-snapshot",
  "--openssl-config",
  "--openssl-legacy-provider",
  "--openssl-shared-config",
  "--pending-deprecation",
  "--perf-basic-prof",
  "--perf-basic-prof-only-functions",
  "--perf-prof",
  "--perf-prof-unwinding-info",
  "--permission",
  "--permission-audit",
  "--preserve-symlinks",
  "--preserve-symlinks-main",
  "--print",
  "--process-timeout",
  "--prof",
  "--prof-process",
  "--redirect-warnings",
  "--report-compact",
  "--report-dir",
  "--report-exclude-env",
  "--report-exclude-network",
  "--report-filename",
  "--report-on-fatalerror",
  "--report-on-process-timeout",
  "--report-on-signal",
  "--report-signal",
  "--report-uncaught-exception",
  "--require",
  "--require-module",
  "--run",
  "--secure-heap",
  "--secure-heap-min",
  "--security-revert",
  "--snapshot-blob",
  "--stack-trace-limit",
  "--strip-types",
  "--test",
  "--test-concurrency",
  "--test-coverage-branches",
  "--test-coverage-exclude",
  "--test-coverage-functions",
  "--test-coverage-include",
  "--test-coverage-include-all",
  "--test-coverage-lines",
  "--test-force-exit",
  "--test-global-setup",
  "--test-isolation",
  "--test-name-pattern",
  "--test-only",
  "--test-random-seed",
  "--test-randomize",
  "--test-reporter",
  "--test-reporter-destination",
  "--test-rerun-failures",
  "--test-shard",
  "--test-skip-pattern",
  "--test-timeout",
  "--test-udp-no-try-send",
  "--test-update-snapshots",
  "--throw-deprecation",
  "--title",
  "--tls-cipher-list",
  "--tls-keylog",
  "--tls-max-v1.2",
  "--tls-max-v1.3",
  "--tls-min-v1.0",
  "--tls-min-v1.1",
  "--tls-min-v1.2",
  "--tls-min-v1.3",
  "--trace-deprecation",
  "--trace-env",
  "--trace-env-js-stack",
  "--trace-env-native-stack",
  "--trace-event-categories",
  "--trace-event-file-pattern",
  "--trace-exit",
  "--trace-promises",
  "--trace-require-module",
  "--trace-sigint",
  "--trace-sync-io",
  "--trace-tls",
  "--trace-uncaught",
  "--trace-warnings",
  "--track-heap-objects",
  "--unhandled-rejections",
  "--use-bundled-ca",
  "--use-env-proxy",
  "--use-largepages",
  "--use-openssl-ca",
  "--use-system-ca",
  "--v8-options",
  "--v8-pool-size",
  "--verify-base-objects",
  "--version",
  "--vfs-load",
  "--warnings",
  "--watch",
  "--watch-kill-signal",
  "--watch-path",
  "--watch-preserve-output",
  "--worker-snapshot",
  "--zero-fill-buffers",
  "[force_fips_crypto_policy]",
  "[has_bench_options]",
  "[has_bench_samples]",
  "[has_bench_warmup]",
  "[has_env_file_string]",
  "[has_eval_string]",
  "[has_test_random_seed]",
  "[ssl_openssl_cert_store]",
  "[vfs_load_set]",
]

/// other names for options, and what they stand for
pub const aliases = [
  #("--debug-brk=", ["--debug-brk"]),
  #("--debug-port", ["--inspect-port"]),
  #("--debug=", ["--debug"]),
  #("--enable-network-family-autoselection", ["--network-family-autoselection"]),
  #("--es-module-specifier-resolution", ["--experimental-specifier-resolution"]),
  #("--experimental-default-config-file", ["--experimental-config-file"]),
  #("--experimental-strip-types", ["--strip-types"]),
  #("--experimental-test-isolation", ["--test-isolation"]),
  #("--force-fips=", ["[force_fips_crypto_policy]", "--force-fips"]),
  #("--inspect-brk-node=", ["--inspect-port", "--inspect-brk-node"]),
  #("--inspect-brk=", ["--inspect-port", "--inspect-brk"]),
  #("--inspect-wait=", ["--inspect-port", "--inspect-wait"]),
  #("--inspect=", ["--inspect-port", "--inspect"]),
  #("--loader", ["--experimental-loader"]),
  #("--print <arg>", ["-pe"]),
  #("--prof-process", ["--prof-process", "--"]),
  #("--report-directory", ["--report-dir"]),
  #("--security-reverts", ["--security-revert"]),
  #("--trace-events-enabled", [
    "--trace-event-categories",
    "v8,node,node.async_hooks",
  ]),
  #("--webstorage", ["--experimental-webstorage"]),
  #("-C", ["--conditions"]),
  #("-c", ["--check"]),
  #("-e", ["--eval"]),
  #("-h", ["--help"]),
  #("-i", ["--interactive"]),
  #("-p", ["--print"]),
  #("-pe", ["--print", "--eval"]),
  #("-r", ["--require"]),
  #("-v", ["--version"]),
]

/// what else an option turns on or off
pub fn implied(name: String) -> List(#(String, Bool)) {
  case name {
    "--bench" -> [#("[has_bench_options]", True)]
    "--bench-isolation" -> [#("[has_bench_options]", True)]
    "--bench-name-pattern" -> [#("[has_bench_options]", True)]
    "--bench-reporter" -> [#("[has_bench_options]", True)]
    "--bench-reporter-destination" -> [#("[has_bench_options]", True)]
    "--bench-samples" -> [
      #("[has_bench_options]", True),
      #("[has_bench_samples]", True),
    ]
    "--bench-warmup" -> [
      #("[has_bench_options]", True),
      #("[has_bench_warmup]", True),
    ]
    "--build-snapshot-config" -> [#("--build-snapshot", True)]
    "--env-file" -> [#("[has_env_file_string]", True)]
    "--env-file-if-exists" -> [#("[has_env_file_string]", True)]
    "--eval" -> [#("[has_eval_string]", True)]
    // two names for one switch
    "--experimental-require-module" -> [#("--require-module", True)]
    "--no-experimental-require-module" -> [#("--require-module", False)]
    "--require-module" -> [#("--experimental-require-module", True)]
    "--no-require-module" -> [#("--experimental-require-module", False)]
    "--experimental-shadow-realm" -> [#("--harmony-shadow-realm", True)]
    "--harmony-shadow-realm" -> [#("--experimental-shadow-realm", True)]
    "--inspect-brk" -> [#("--inspect", True)]
    "--inspect-brk-node" -> [#("--inspect", True)]
    "--inspect-wait" -> [#("--inspect", True)]
    "--no-harmony-shadow-realm" -> [#("--experimental-shadow-realm", False)]
    "--node-memory-debug" -> [
      #("--debug-arraybuffer-allocations", True),
      #("--verify-base-objects", True),
    ]
    "--report-signal" -> [#("--report-on-signal", True)]
    "--test-random-seed" -> [#("[has_test_random_seed]", True)]
    "--trace-env-js-stack" -> [#("--trace-env", True)]
    "--trace-env-native-stack" -> [#("--trace-env", True)]
    "--use-bundled-ca" -> [#("[ssl_openssl_cert_store]", False)]
    "--use-openssl-ca" -> [#("[ssl_openssl_cert_store]", True)]
    "--vfs-load" -> [#("[vfs_load_set]", True)]
    "--watch-path" -> [#("--watch", True)]
    _ -> []
  }
}

/// the options that V8 knows
pub const engine_names =
  " abort-on-bad-builtin-profile-data abort-on-contradictory-flags abort-on-far-code-range abort-on-uncaught-exception additive-safe-int-feedback adjust-os-scheduling-parameters allocation-buffer-parking allocation-site-pretenuring allocation-site-tracking allow-natives-for-differential-fuzzing allow-natives-syntax allow-overwriting-for-next-flag allow-unsafe-function-constructor always-osr always-osr-from-maglev always-sparkplug always-use-string-forwarding-table analyze-environment-liveness arm-arch asm-wasm-lazy-compilation assert-types async-stack-traces baseline-batch-compilation baseline-batch-compilation-threshold battery-saver-mode better-code-range-allocation black-allocated-pages builtin-subclassing builtins-effects-src builtins-in-stack-traces bytecode-compiler-ablation-amount bytecode-old-age bytecode-old-time cache-property-key-string-adds cache-prototype-transitions cet-compatible check-handle-count clear-exceptions-on-js-entry clear-free-memory clone-object-sidestep-transitions code-comments code-stats compact compact-code-space compact-on-every-full-gc compact-with-stack compaction-max-evacuated-bytes-mb compaction-max-evacuated-bytes-mb-for-optimize-memory compaction-max-evacuated-bytes-mb-for-reduce-memory compaction-target-fragmentation-percent-for-optimize-memory compaction-target-fragmentation-percent-for-reduce-memory compilation-cache concurrent-array-buffer-sweeping concurrent-builtin-generation concurrent-cache-deserialization concurrent-maglev-high-priority-threads concurrent-maglev-max-threads concurrent-marking concurrent-marking-high-priority-threads concurrent-marking-max-worker-num concurrent-minor-ms-marking concurrent-osr concurrent-recompilation concurrent-recompilation-delay concurrent-recompilation-front-running concurrent-recompilation-queue-length concurrent-sparkplug concurrent-sparkplug-high-priority-threads concurrent-sparkplug-max-threads concurrent-sweeping concurrent-turbo-tracing concurrent-turbofan-max-threads conservative-stack-scanning correctness-fuzzer-suppressions cppgc-random-gc-interval cppgc-young-generation cppheap-concurrent-marking cppheap-incremental-marking cpu-profiler-sampling-interval csa-trap-on-node debug-code deduplicate-heap-number-requests default-to-experimental-regexp-engine deopt-every-n-times detailed-error-stack-trace detailed-line-info detect-ineffective-gcs-near-heap-limit dict-property-const-tracking direct-handle disable-abortjs disable-optimizing-compilers disable-write-barriers disallow-code-generation-from-strings disallow-unsafe-flags double-string-cache-size dump-allocations-digest-at-alloc dump-builtins-hashes-to-file dump-wasm-module dump-wasm-module-path efficiency-mode efficiency-mode-delay-turbofan-multiply efficiency-mode-disable-turbofan embedded-src embedded-variant empty-context-extension-dep enable-32dregs enable-allocation-failures-optimize-memory enable-allocation-failures-optimize-memory-ignoring-priority enable-allocation-folding enable-armv7 enable-armv8 enable-avx enable-avx-vnni enable-avx-vnni-int8 enable-avx2 enable-bmi1 enable-bmi2 enable-bytecode-compiler-ablation enable-enumerated-keyed-access-bytecode enable-etw-by-custom-filter-only enable-etw-stack-walking enable-experimental-regexp-engine enable-experimental-regexp-engine-on-excessive-backtracks enable-f16c enable-fma3 enable-lazy-source-positions enable-lzcnt enable-neon enable-parser-ablation enable-popcnt enable-preparser-ablation enable-regexp-unaligned-accesses enable-sahf enable-sharedarraybuffer-per-context enable-slow-asserts enable-source-at-csa-bind enable-sse3 enable-sse4-1 enable-sse4-2 enable-ssse3 enable-sudiv enable-testing-opcode-in-wasm enable-unconditional-write-barriers enable-vfp3 ephemeron-fixpoint-iterations etw-trace-debug exit-on-contradictory-flags experimental experimental-embedder-instance-types experimental-flush-embedded-blob-icache experimental-fuzzing experimental-regexp-engine-capture-group-opt experimental-regexp-engine-capture-group-opt-max-memory-usage experimental-report-exceptions-from-callbacks experimental-stack-trace-frames experimental-wasm-acquire-release experimental-wasm-assume-ref-cast-succeeds experimental-wasm-branch-hinting experimental-wasm-compilation-hints experimental-wasm-custom-descriptors experimental-wasm-exnref experimental-wasm-fp16 experimental-wasm-growable-stacks experimental-wasm-imported-strings-utf8 experimental-wasm-instruction-tracing experimental-wasm-js-interop experimental-wasm-legacy-eh experimental-wasm-memory-control experimental-wasm-pgo-from-file experimental-wasm-pgo-to-file experimental-wasm-rab-integration experimental-wasm-ref-cast-nop experimental-wasm-revectorize experimental-wasm-shared experimental-wasm-skip-bounds-checks experimental-wasm-skip-null-checks experimental-wasm-stringref experimental-wasm-type-reflection experimental-wasm-wasmfx expose-async-hooks expose-cputracemark-as expose-externalize-string expose-gc expose-gc-as expose-ignition-statistics expose-inspector-scripts expose-memory-corruption-api expose-statistics expose-trigger-failure extensible-ro-snapshot external-memory-accounted-in-global-limit external-memory-max-growing-factor external-memory-max-reasonable-size fast-api-allow-float-in-sim fast-map-update fast-properties-soft-limit feedback-normalization fixed-array-bounds-checks fixed-margin-for-input-handling flush-baseline-code flush-bytecode flush-code-based-on-tab-visibility flush-code-based-on-time flush-liftoff-code for-of-optimization force-emit-interrupt-budget-checks force-long-branches force-memory-protection-keys force-slow-path freeze-flags-after-init function-context-cells function-context-cells-max-size future fuzzer-gc-analysis fuzzer-random-seed fuzzing fuzzing-and-concurrent-recompilation gc-fake-mmap gc-global gc-interval gc-memory-reducer-start-delay-ms gc-speed-uses-counters gc-stats gc-verbose gdbjit gdbjit-dump gdbjit-dump-filter gdbjit-full handle-weak-ref-weakly-in-minor-gc hard-abort harmony harmony-import-attributes harmony-intl-best-fit-matcher harmony-shadow-realm harmony-shipping harmony-struct harmony-temporal hash-seed heap-growing-percent heap-profiler-show-hidden-objects heap-profiler-trace-objects heap-profiler-use-embedder-graph heap-snapshot-on-gc heap-snapshot-on-oom heap-snapshot-path heap-snapshot-string-limit help high-end-android high-end-android-physical-memory-threshold histogram-interval hole-fuzzing icu-british-remove-full-weekday-comma icu-datetime-compat-lang icu-default-italian-number-grouping-always icu-timezone-data idle-gc-on-context-disposal ignition-elide-noneffectful-bytecodes ignition-elide-redundant-tdz-checks ignition-filter-expression-positions ignition-reo ignition-share-named-property-feedback incremental-marking incremental-marking-for-gc-in-background incremental-marking-hard-trigger incremental-marking-soft-trigger incremental-marking-task incremental-marking-unified-schedule ineffective-gc-includes-global ineffective-gc-mutator-utilization-threshold ineffective-gc-size-threshold ineffective-gcs-forces-last-resort initial-heap-size initial-old-space-size initial-shared-heap-size inline-date-accessors inline-new inspector-live-edit intel-jcc-erratum-mitigation internalize-on-the-fly interpreted-frames-native-stack invocation-count-for-early-optimization invocation-count-for-feedback-allocation invocation-count-for-maglev invocation-count-for-maglev-osr invocation-count-for-maglev-with-delay invocation-count-for-osr invocation-count-for-turbofan is-standalone-d8-shell jit-fuzzing jitless js-atomics-pause js-base-64 js-decorators js-defer-import-eval js-error-iserror js-esm-ns-reexport js-explicit-resource-management js-immutable-arraybuffer js-intl-locale-variants js-iterator-sequencing js-nonextensible-applies-to-private js-promise-try js-regexp-duplicate-named-groups js-regexp-escape js-regexp-modifiers js-shipping js-source-phase-imports js-staging js-sum-precise js-upsert json-stringify-fast-path large-page-pool late-heap-limit-check lazy lazy-compile-dispatcher lazy-compile-dispatcher-max-threads lazy-eval lazy-feedback-allocation lazy-new-space-shrinking lazy-streaming liftoff liftoff-only lite-mode ll-prof local-off-stack-check log log-all log-code log-code-disassemble log-colour log-deopt log-feedback-vector log-function-events log-ic log-internal-timer-events log-maps log-maps-details log-or-trace-osr log-source-code log-source-position log-timer-events logfile logfile-per-isolate maglev maglev-allocation-folding maglev-as-top-tier maglev-assert maglev-assert-stack-size maglev-assert-types maglev-break-on-entry maglev-build-code-on-background maglev-cons-string-elision maglev-cse maglev-deopt-data-on-background maglev-destroy-on-background maglev-escape-analysis maglev-filter maglev-function-context-specialization maglev-future maglev-hoist-osr-value-phi-untagging maglev-inline-api-calls maglev-inline-date-accessors maglev-inlining maglev-licm maglev-loop-peeling maglev-loop-peeling-max-size maglev-loop-peeling-max-size-cumulative maglev-max-small-graph-size maglev-non-eager-inlining maglev-object-tracking maglev-optimistic-peeled-loops maglev-osr maglev-overwrite-budget maglev-overwrite-osr-budget maglev-poly-calls maglev-pretenure-store-values maglev-print-bytecode maglev-print-feedback maglev-print-filter maglev-print-inlined maglev-print-provenance maglev-range-analysis maglev-range-verification maglev-reuse-stack-slots maglev-speculative-hoist-phi-untagging maglev-stats maglev-stats-nvp maglev-truncated-int32-phis maglev-truncation maglev-untagged-phis managed-zone-memory managed-zone-memory-for-isolate-independent-memory manual-evacuation-candidates-selection map-counters max-fast-properties max-heap-size max-inlined-bytecode-size max-inlined-bytecode-size-absolute max-inlined-bytecode-size-cumulative max-inlined-bytecode-size-small max-inlined-bytecode-size-small-total max-inlined-bytecode-size-small-with-heapnum-in-out max-large-page-pool-size max-lazy max-maglev-eager-inlined-bytecode-size max-maglev-hard-inline-depth max-maglev-inline-depth max-maglev-inlined-bytecode-size max-maglev-inlined-bytecode-size-cumulative max-maglev-inlined-bytecode-size-small max-maglev-inlined-bytecode-size-small-total max-maglev-inlined-bytecode-size-small-with-heapnum-in-out max-old-space-size max-opt max-optimized-bytecode-size max-semi-space-size max-serializer-nesting max-shared-heap-size max-stack-trace-source-length max-turbolev-eager-inlined-bytecode-size max-turbolev-inline-depth max-valid-polymorphic-map-count max-wasm-functions mcpu mega-dom-ic memory-balancer memory-balancer-c-value memory-pool memory-pool-release-before-memory-pressure-gcs memory-pool-release-on-malloc-failures memory-pool-share-memory-on-teardown memory-pool-timeout memory-protection-keys memory-reducer memory-reducer-delay-ms memory-reducer-for-small-heaps memory-reducer-gc-count memory-saver-mode merge-background-deserialized-script-with-compilation-cache min-inlining-frequency min-maglev-inlining-frequency min-semi-space-size minimum-invocations-after-ic-update minimum-invocations-before-optimization minor-gc-task minor-gc-task-trigger minor-gc-task-with-lower-priority minor-ms minor-ms-concurrent-marking-trigger minor-ms-max-page-age minor-ms-min-lab-size-kb minor-ms-min-new-space-capacity-for-concurrent-marking-mb minor-ms-page-promotion-max-lab-threshold minor-ms-page-promotion-threshold minor-ms-shortcut-strings minor-ms-trace-fragmentation mock-arraybuffer-allocator mock-arraybuffer-allocator-limit move-object-start multi-mapped-mock-allocator native-code-counters new-old-generation-heap-size omit-default-ctors opt optimize-for-input-handling optimize-for-size optimize-gc-for-battery optimize-maglev-optimizes-to-turbofan optimize-on-next-call-optimizes-to-maglev osr-from-maglev osr-from-maglev-interrupt-scale-factor osr-to-tierup page-promotion page-promotion-threshold parallel-compaction parallel-compile-tasks-for-eager-toplevel parallel-compile-tasks-for-lazy parallel-gc-clearing parallel-marking parallel-pause-for-gc-in-background parallel-pointer-update parallel-reclaim-unmodified-wrappers parallel-scavenge parse-only parser-ablation-amount partial-constant-pool perf-basic-prof perf-basic-prof-only-functions perf-basic-prof-path perf-prof perf-prof-annotate-wasm perf-prof-delete-file perf-prof-path perf-prof-unwinding-info perfetto-code-logger precise-object-pinning preconfigured-old-space-size predictable predictable-gc-schedule preparser-ablation-amount print-all-code print-all-exceptions print-ast print-break-location print-builtin-code print-builtin-code-filter print-builtin-size print-bytecode print-bytecode-filter print-code print-code-verbose print-deopt-stress print-feature-flags-json print-flag-values print-gc-clearing-dependency-graph print-global-handles print-handles print-maglev-code print-maglev-deopt-verbose print-maglev-graph print-maglev-graphs print-opt-code print-opt-code-filter print-opt-source print-regexp-bytecode print-regexp-code print-regexp-graph print-scopes print-turbolev-frontend print-turbolev-inline-functions print-wasm-code print-wasm-code-function-index print-wasm-offheap-memory-size print-wasm-stub-code prof prof-browser-mode prof-cpp prof-include-idle prof-sampling-interval profile-deserialization profile-guided-optimization profile-guided-optimization-for-empty-feedback-vector profile-heap-snapshot proto-assign-seq-lazy-func-opt proto-assign-seq-opt proto-assign-seq-opt-count random-gc-interval random-seed randomize-all-allocations rcs rcs-cpu-time reclaim-unmodified-wrappers redirect-code-traces redirect-code-traces-to regexp-assemble-from-bytecode regexp-backtracks-before-fallback regexp-bytecode-analysis regexp-interpret-all regexp-optimization regexp-peephole-optimization regexp-possessive-quantifier regexp-quick-check regexp-results-cache regexp-simd regexp-tier-up regexp-tier-up-ticks regexp-unroll rehash-snapshot reopt-after-lazy-deopts reorder-builtins reserve-inline-budget-scale-factor resize-large-object retain-maps-for-n-gc reuse-scope-infos runtime-call-stats safepoint-bump-qos-class sampling-heap-profiler-suppress-randomness sandbox-fuzzing sandbox-testing scavenger-chaos-mode scavenger-chaos-mode-threshold scavenger-conservative-object-pinning scavenger-precise-object-pinning scavenger-promote-quarantined-pages scavenger-updates-allocation-limit script-context-cells script-streaming semi-space-growth-factor serialization-statistics shared-heap shared-string-table shared-strings short-builtin-calls shortcut-strings-with-stack sim-arm64-optional-features simulator-debugger single-generation single-threaded single-threaded-gc single-threaded-gc-in-background slow-debug-code slow-histograms smi-string-cache-size sparkplug sparkplug-filter sparkplug-needs-short-builtins sparkplug-plus specialize-code-for-one-byte-seq-strings stack-size stack-trace-limit stack-trace-on-illegal startup-blob startup-src sticky-mark-bits stress-background-compile stress-branch-hinting stress-compaction stress-compaction-random stress-concurrent-allocation stress-concurrent-inlining stress-concurrent-inlining-attach-code stress-flush-code stress-gc-during-compilation stress-ic stress-incremental-marking stress-inline stress-lazy stress-lazy-compilation stress-lazy-source-positions stress-maglev stress-marking stress-per-context-marking-worklist stress-runs stress-sampling-allocation-profiler stress-scavenge stress-scavenger-conservative-object-pinning stress-scavenger-conservative-object-pinning-random stress-snapshot stress-validate-asm stress-wasm-code-gc stress-wasm-memory-moving stress-wasm-stack-switching strict-termination-checks string-slices super-ic suppress-asm-messages switch-table-min-cases switch-table-spread-threshold target-arch target-is-simulator target-os test-only-unsafe test-small-max-function-context-stub-size testing-bool-flag testing-bool-flag-A testing-bool-flag-B testing-bool-flag-C testing-float-flag testing-int-flag testing-maybe-bool-flag testing-prng-seed testing-string-flag text-is-readable trace trace-all-uses trace-allocation-stack-interval trace-asm-parser trace-asm-scanner trace-asm-time trace-backing-store trace-baseline trace-baseline-batch-compilation trace-block-coverage trace-code-range-allocation trace-compilation-dependencies trace-compiler-dispatcher trace-concurrent-marking trace-concurrent-recompilation trace-context-disposal trace-contexts trace-creation-allocation-sites trace-deopt trace-deopt-verbose trace-deserialization trace-detached-contexts trace-duplicate-threshold-kb trace-elements-transitions trace-environment-liveness trace-evacuation trace-evacuation-candidates trace-experimental-regexp-engine trace-file-names trace-flush-code trace-for-in-enumerate trace-fragmentation trace-fragmentation-verbose trace-gc trace-gc-freelists trace-gc-freelists-verbose trace-gc-heap-layout trace-gc-heap-layout-ignore-minor-gc trace-gc-ignore-scavenger trace-gc-nvp trace-gc-object-stats trace-gc-verbose trace-generalization trace-heap-broker trace-heap-broker-verbose trace-ignition-codegen trace-ignition-dispatches-output-file trace-incremental-marking trace-isolates trace-lazy trace-liftoff trace-maglev-escape-analysis trace-maglev-graph-building trace-maglev-inlining trace-maglev-kna-processor trace-maglev-loop-speeling trace-maglev-object-tracking trace-maglev-phi-untagging trace-maglev-range-analysis trace-maglev-regalloc trace-maglev-truncation trace-memory-balancer trace-memory-reducer trace-migration trace-minor-ms-parallel-marking trace-module-status trace-mutator-utilization trace-normalization trace-number-string-cache trace-opt trace-opt-stats trace-opt-status trace-opt-verbose trace-osr trace-page-promotions trace-parallel-scavenge trace-pending-allocations trace-pretenuring trace-pretenuring-statistics trace-protector-invalidation trace-prototype-users trace-rail trace-read-only-promotion trace-read-only-promotion-verbose trace-regexp-assembler trace-regexp-bytecode-analysis trace-regexp-bytecodes trace-regexp-compiler trace-regexp-graph trace-regexp-graph-building trace-regexp-parser trace-regexp-peephole-optimization trace-regexp-tier-up trace-representation trace-resize-large-object trace-serializer trace-side-effect-free-debug-evaluate trace-store-elimination trace-stress-marking trace-stress-scavenge trace-temporal trace-track-allocation-sites trace-turbo trace-turbo-alloc trace-turbo-bailouts trace-turbo-ceq trace-turbo-cfg-file trace-turbo-escape trace-turbo-file-prefix trace-turbo-filter trace-turbo-graph trace-turbo-inlining trace-turbo-jt trace-turbo-load-elimination trace-turbo-loop trace-turbo-path trace-turbo-reduction trace-turbo-scheduled trace-turbo-scheduler trace-turbo-stack-accesses trace-turbo-trimming trace-turbo-types trace-unmapper trace-verify-csa trace-wasm trace-wasm-code-gc trace-wasm-compilation-hints trace-wasm-compilation-times trace-wasm-compiler trace-wasm-decoder trace-wasm-generate-compilation-hints trace-wasm-globals trace-wasm-inlining trace-wasm-instances trace-wasm-lazy-compilation trace-wasm-loop-peeling trace-wasm-memory trace-wasm-native-heap trace-wasm-offheap-memory trace-wasm-revectorize trace-wasm-serialization trace-wasm-simd-shuffle trace-wasm-stack-switching trace-wasm-streaming trace-wasm-typer trace-zone-stats trace-zone-type-stats track-array-buffer-views track-detached-contexts track-field-types track-gc-object-stats transition-strings-during-gc-with-stack trap-on-abort trim-descriptor-arrays-in-gc trim-descriptor-arrays-in-gc-with-stack turbo-allocation-folding turbo-always-optimize-spills turbo-cf-optimization turbo-compress-frame-translations turbo-elide-frames turbo-escape turbo-fast-api-calls turbo-filter turbo-inline-array-builtins turbo-inline-js-wasm-calls turbo-inlining turbo-instruction-scheduling turbo-jt turbo-load-elimination turbo-log-builtins-count-input turbo-loop-peeling turbo-loop-rotation turbo-loop-variable turbo-move-optimization turbo-optimize-apply turbo-optimize-inlined-js-wasm-wrappers turbo-optimize-math-minmax turbo-profiling turbo-profiling-input turbo-profiling-output turbo-profiling-verbose turbo-rewrite-far-jumps turbo-splitting turbo-stats turbo-stats-nvp turbo-stats-wasm turbo-store-elimination turbo-stress-instruction-scheduling turbo-string-builder turbo-typer-hardening turbo-verify turbo-verify-allocation turbo-verify-machine-graph turbo-wasm-address-reassociation turbofan turbofan-inline-date-accessors turbolev turbolev-additive-safe-int-feedback turbolev-future turbolev-inline-js-wasm-wrappers turbolev-non-eager-inlining turboshaft turboshaft-assert-types turboshaft-enable-debug-features turboshaft-load-elimination turboshaft-loop-unrolling turboshaft-string-concat-escape-analysis turboshaft-trace-emitted turboshaft-trace-if-else-to-switch turboshaft-trace-intermediate-reductions turboshaft-trace-load-elimination turboshaft-trace-reduction turboshaft-trusted-load-elimination turboshaft-typed-optimizations turboshaft-verify-load-store-taggedness turboshaft-wasm-in-js-inlining turboshaft-wasm-load-elimination typed-array-length-loading unbox-double-arrays unmap-holes use-external-strings use-ic use-marking-progress-bar use-original-message-for-stack-trace use-osr use-std-math-pow use-strict v8-os-page-size validate-asm verify-bytecode-full verify-bytecode-light verify-code-merge verify-csa verify-get-js-builtin-state verify-heap verify-predictable verify-simplified-lowering verify-snapshot-checksum verify-turboshaft verify-write-barriers vtune-prof-annotate-wasm warn-about-builtin-profile-data wasm-allow-mixed-eh-for-testing wasm-assert-types wasm-async-compilation wasm-bounds-checks wasm-bulkmem-inlining wasm-caching-hard-threshold wasm-caching-threshold wasm-caching-timeout-ms wasm-capi-thread-pool-size wasm-code-coverage wasm-code-gc wasm-debug-mask-for-testing wasm-deopt wasm-deopts-per-function-limit wasm-disassembly-max-mb wasm-dynamic-tiering wasm-eager-tier-up-function wasm-enforce-bounds-checks wasm-fast-api wasm-fuzzer-gen-test wasm-generate-compilation-hints wasm-generic-wrapper wasm-inlining wasm-inlining-budget wasm-inlining-call-indirect wasm-inlining-factor wasm-inlining-ignore-call-counts wasm-inlining-max-size wasm-inlining-min-budget wasm-jitless wasm-jitless-if-available-for-testing wasm-lazy-compilation wasm-lazy-validation wasm-loop-peeling wasm-loop-peeling-max-size wasm-loop-unrolling wasm-math-intrinsics wasm-max-code-space-size-mb wasm-max-committed-code-mb wasm-max-initial-code-space-reservation wasm-max-mem-pages wasm-max-module-size wasm-max-table-size wasm-memory64-trap-handling wasm-native-module-cache wasm-num-compilation-tasks wasm-opt wasm-stack-checks wasm-stack-switching-stack-size wasm-staging wasm-sync-tier-up wasm-test-streaming wasm-tier-mask-for-testing wasm-tier-up wasm-tier-up-filter wasm-tiering-budget wasm-trace-native wasm-wrapper-tiering-budget win64-unwinding-info zero-unused-memory zone-stats-tolerance "
