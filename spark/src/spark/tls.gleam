import arc/host.{HostMethod}
import spark/builtin.{type Builtin, Builtin}
import spark/io.{TrustedRoots}
import spark/js

/// node:tls, which so far has rootCertificates, getCACertificates and the
/// default version and renegotiation constants. The certificates are the host's
/// answer to TrustedRoots. It can't make connections
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:tls",
    source: js.tls,
    natives: fn(io) {
      [
        HostMethod("certificates", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, TrustedRoots)
        }),
      ]
    },
    dependencies: ["spark:errors"],
    optional: [],
    exports: [
      "CLIENT_RENEG_LIMIT", "CLIENT_RENEG_WINDOW", "DEFAULT_ECDH_CURVE",
      "DEFAULT_MIN_VERSION", "DEFAULT_MAX_VERSION", "rootCertificates",
      "getCACertificates", "setDefaultCACertificates", "checkServerIdentity",
      "createSecureContext", "SecureContext", "TLSSocket", "Server",
      "createServer", "connect",
    ],
    globals: [],
  )
}
