//// X.509 certificates: what they say, in openssl's words

import gleam/bit_array
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import spark/tls/der.{type Der, Der}

pub type Certificate {
  Certificate(
    der: BitArray,
    /// 1 to 3
    version: Int,
    serial: BitArray,
    signature_algorithm: String,
    issuer: Name,
    subject: Name,
    /// seconds since the start of 1970
    not_before: Int,
    not_after: Int,
    /// the key's own certificate entry, as DER
    key_info: BitArray,
    key: PublicKey,
    extensions: List(Extension),
    signature: Signature,
  )
}

/// what was signed, how, and the signature, all as they were
pub type Signature {
  Signature(
    signed: BitArray,
    algorithm: String,
    params: BitArray,
    bytes: BitArray,
  )
}

/// the signature on a certificate, or on anything else put together like one
pub fn signature(parts: List(Der)) -> Result(Signature, Nil) {
  case parts {
    [signed, algorithm, bytes] -> {
      use oid <- result.try(algorithm_of(algorithm))
      use fields <- result.try(der.all(algorithm.content))
      use bytes <- result.map(der.bit_string(bytes))
      let params =
        list.drop(fields, 1)
        |> list.first
        |> result.map(fn(params) { params.whole })
        |> result.unwrap(<<>>)
      Signature(signed: signed.whole, algorithm: oid, params:, bytes:)
    }
    _ -> Error(Nil)
  }
}

/// whether the key with this entry made the signature
pub fn made_by(signature: Signature, key_info: BitArray) -> Bool {
  verify(
    signature.algorithm,
    signature.params,
    signature.signed,
    signature.bytes,
    key_info,
  )
}

@external(erlang, "spark_tls_ffi", "verify")
fn verify(
  algorithm: String,
  params: BitArray,
  signed: BitArray,
  signature: BitArray,
  key_info: BitArray,
) -> Bool

/// who it's about. Each part is a list, nearly always of one, and each of those
/// is what kind of name it is and the name
pub type Name {
  Name(parts: List(List(#(String, String))))
}

pub type PublicKey {
  Rsa(modulus: BitArray, exponent: BitArray)
  /// `curve` is its object identifier
  Ec(curve: String, point: BitArray)
  OtherKey(algorithm: String, key: BitArray)
}

pub type Extension {
  Extension(oid: String, critical: Bool, value: BitArray)
}

pub fn decode(bytes: BitArray) -> Result(Certificate, Nil) {
  use #(outer, _) <- result.try(der.first(bytes))
  use parts <- result.try(der.open(outer, 0x30))
  use signature <- result.try(signature(parts))
  use signed <- result.try(list.first(parts))
  use fields <- result.try(der.open(signed, 0x30))
  let #(version, fields) = case fields {
    [Der(tag: 0xa0, content: <<2, 1, version>>, ..), ..rest] -> #(
      version + 1,
      rest,
    )
    _ -> #(1, fields)
  }
  case fields {
    [serial, algorithm, issuer, validity, subject, key_info, ..rest] -> {
      use algorithm <- result.try(algorithm_of(algorithm))
      use issuer <- result.try(name(issuer))
      use subject <- result.try(name(subject))
      use times <- result.try(der.open(validity, 0x30))
      use times <- result.try(list.try_map(times, time))
      // the rest of a certificate can still be read
      let key =
        public_key(key_info)
        |> result.unwrap(OtherKey(algorithm: "", key: <<>>))
      use extensions <- result.try(extensions(rest))
      case times {
        [not_before, not_after] ->
          Ok(Certificate(
            der: outer.whole,
            version:,
            serial: serial.content,
            signature_algorithm: algorithm,
            issuer:,
            subject:,
            not_before:,
            not_after:,
            key_info: key_info.whole,
            key:,
            extensions:,
            signature:,
          ))
        _ -> Error(Nil)
      }
    }
    _ -> Error(Nil)
  }
}

pub fn algorithm_of(der: Der) -> Result(String, Nil) {
  case der.open(der, 0x30) {
    Ok([Der(tag: 0x06, content:, ..), ..]) -> Ok(der.oid(content))
    _ -> Error(Nil)
  }
}

pub fn name(der: Der) -> Result(Name, Nil) {
  use sets <- result.try(der.open(der, 0x30))
  use parts <- result.map(
    list.try_map(sets, fn(set) {
      use pairs <- result.try(der.open(set, 0x31))
      use pair <- list.try_map(pairs)
      case der.open(pair, 0x30) {
        Ok([Der(tag: 0x06, content:, ..), value]) -> {
          use text <- result.map(der.text(value))
          #(short_name(der.oid(content)), text)
        }
        _ -> Error(Nil)
      }
    }),
  )
  Name(parts:)
}

fn short_name(oid: String) -> String {
  case oid {
    "2.5.4.3" -> "CN"
    "2.5.4.4" -> "SN"
    "2.5.4.5" -> "serialNumber"
    "2.5.4.6" -> "C"
    "2.5.4.7" -> "L"
    "2.5.4.8" -> "ST"
    "2.5.4.9" -> "street"
    "2.5.4.10" -> "O"
    "2.5.4.11" -> "OU"
    "2.5.4.12" -> "title"
    "2.5.4.13" -> "description"
    "2.5.4.15" -> "businessCategory"
    "2.5.4.17" -> "postalCode"
    "2.5.4.41" -> "name"
    "2.5.4.42" -> "GN"
    "2.5.4.43" -> "initials"
    "2.5.4.44" -> "generationQualifier"
    "2.5.4.45" -> "x500UniqueIdentifier"
    "2.5.4.46" -> "dnQualifier"
    "2.5.4.65" -> "pseudonym"
    "2.5.4.97" -> "organizationIdentifier"
    "0.9.2342.19200300.100.1.1" -> "UID"
    "0.9.2342.19200300.100.1.25" -> "DC"
    "1.2.840.113549.1.9.1" -> "emailAddress"
    "1.2.840.113549.1.9.2" -> "unstructuredName"
    "1.3.6.1.4.1.311.60.2.1.1" -> "jurisdictionL"
    "1.3.6.1.4.1.311.60.2.1.2" -> "jurisdictionST"
    "1.3.6.1.4.1.311.60.2.1.3" -> "jurisdictionC"
    _ -> oid
  }
}

/// whether two names are the same to openssl, which doesn't mind capitals or
/// extra spaces
pub fn same_name(a: Name, b: Name) -> Bool {
  a == b || plain(a) == plain(b)
}

pub fn plain(name: Name) -> List(List(#(String, String))) {
  use part <- list.map(name.parts)
  use #(kind, text) <- list.map(part)
  let words =
    string.lowercase(text)
    |> string.split(" ")
    |> list.filter(fn(word) { word != "" })
  #(kind, string.join(words, " "))
}

pub fn time(der: Der) -> Result(Int, Nil) {
  use text <- result.try(bit_array.to_string(der.content))
  let text = case der.tag, text {
    0x17, "0" <> _ | 0x17, "1" <> _ | 0x17, "2" <> _ -> "20" <> text
    0x17, "3" <> _ | 0x17, "4" <> _ -> "20" <> text
    0x17, _ -> "19" <> text
    _, _ -> text
  }
  let part = fn(from, size) { int.parse(string.slice(text, from, size)) }
  use year <- result.try(part(0, 4))
  use month <- result.try(part(4, 2))
  use day <- result.try(part(6, 2))
  use hour <- result.try(part(8, 2))
  use minute <- result.try(part(10, 2))
  use second <- result.map(part(12, 2))
  days_before(year, month, day) * 86_400 + hour * 3600 + minute * 60 + second
}

/// how many days there are between the start of 1970 and this one
fn days_before(year: Int, month: Int, day: Int) -> Int {
  // years that start in march end with the leap day
  let year = case month <= 2 {
    True -> year - 1
    False -> year
  }
  let month = { month + 9 } % 12
  year
  * 365
  + year
  / 4
  - year
  / 100
  + year
  / 400
  + { month * 153 + 2 }
  / 5
  + day
  - 719_469
}

/// the same, the other way round
fn day_of(days: Int) -> #(Int, Int, Int) {
  let days = days + 719_468
  let era = days / 146_097
  let day = days % 146_097
  let year = { day - day / 1460 + day / 36_524 - day / 146_096 } / 365
  let of_year = day - { 365 * year + year / 4 - year / 100 }
  let month = { 5 * of_year + 2 } / 153
  let of_month = of_year - { 153 * month + 2 } / 5 + 1
  let #(month, later) = case month < 10 {
    True -> #(month + 3, 0)
    False -> #(month - 9, 1)
  }
  #(year + era * 400 + later, month, of_month)
}

/// such as "Sep  3 21:40:37 2022 GMT"
pub fn show_time(seconds: Int) -> String {
  let #(year, month, day) = day_of(seconds / 86_400)
  let rest = seconds % 86_400
  let two = fn(n) { string.pad_start(int.to_string(n), 2, "0") }
  string.slice("JanFebMarAprMayJunJulAugSepOctNovDec", month * 3 - 3, 3)
  <> " "
  <> string.pad_start(int.to_string(day), 2, " ")
  <> " "
  <> two(rest / 3600)
  <> ":"
  <> two(rest / 60 % 60)
  <> ":"
  <> two(rest % 60)
  <> " "
  <> int.to_string(year)
  <> " GMT"
}

pub fn public_key(info: Der) -> Result(PublicKey, Nil) {
  case der.open(info, 0x30) {
    Ok([algorithm, key]) -> {
      use oid <- result.try(algorithm_of(algorithm))
      use key <- result.try(der.bit_string(key))
      case oid {
        "1.2.840.113549.1.1.1" | "1.2.840.113549.1.1.10" -> rsa(key)
        "1.2.840.10045.2.1" -> {
          use curve <- result.map(case der.open(algorithm, 0x30) {
            Ok([_, Der(tag: 0x06, content:, ..)]) -> Ok(der.oid(content))
            Ok(_) -> Ok("")
            Error(Nil) -> Error(Nil)
          })
          Ec(curve:, point: key)
        }
        _ -> Ok(OtherKey(algorithm: oid, key:))
      }
    }
    _ -> Error(Nil)
  }
}

fn rsa(key: BitArray) -> Result(PublicKey, Nil) {
  use #(outer, _) <- result.try(der.first(key))
  case der.open(outer, 0x30) {
    Ok([modulus, exponent]) ->
      Ok(Rsa(der.trim_zeros(modulus.content), der.trim_zeros(exponent.content)))
    _ -> Error(Nil)
  }
}

fn extensions(fields: List(Der)) -> Result(List(Extension), Nil) {
  case list.find(fields, fn(field) { field.tag == 0xa3 }) {
    Error(Nil) -> Ok([])
    Ok(field) -> {
      use #(outer, _) <- result.try(der.first(field.content))
      use each <- result.try(der.open(outer, 0x30))
      use each <- list.try_map(each)
      case der.open(each, 0x30) {
        Ok([oid, Der(tag: 0x01, content:, ..), value]) ->
          Ok(Extension(der.oid(oid.content), content != <<0>>, value.content))
        Ok([oid, value]) ->
          Ok(Extension(der.oid(oid.content), False, value.content))
        _ -> Error(Nil)
      }
    }
  }
}

pub fn extension(cert: Certificate, oid: String) -> Option(Extension) {
  list.find(cert.extensions, fn(extension) { extension.oid == oid })
  |> option.from_result
}

/// whether the certificate has the key of one that signs others, and how many
/// more of those there may be below it
pub type Constraint {
  Constraint(signs_others: Bool, at_most: Option(Int))
}

pub fn basic_constraint(cert: Certificate) -> Option(Constraint) {
  use extension <- option.map(extension(cert, "2.5.29.19"))
  let fields =
    der.first(extension.value)
    |> result.try(fn(found) { der.open(found.0, 0x30) })
    |> result.unwrap([])
  case fields {
    [Der(tag: 0x01, content:, ..), ..rest] ->
      Constraint(
        signs_others: content != <<0>>,
        at_most: list.first(rest)
          |> result.try(der.integer)
          |> option.from_result,
      )
    _ -> Constraint(signs_others: False, at_most: None)
  }
}

/// the bits of a key usage, the first one the highest of 16. None for a key
/// that says nothing about it, which can be used for all
pub fn key_usage(cert: Certificate) -> Option(Int) {
  use extension <- option.then(extension(cert, "2.5.29.15"))
  case der.first(extension.value) {
    Ok(#(Der(content: <<_unused, high, low, _:bits>>, ..), _)) ->
      Some(high * 256 + low)
    Ok(#(Der(content: <<_unused, high>>, ..), _)) -> Some(high * 256)
    _ -> Some(0)
  }
}

pub const signs_certificates = 0x0400

pub const signs_lists = 0x0200

pub fn may(cert: Certificate, usage: Int) -> Bool {
  case key_usage(cert) {
    None -> True
    Some(bits) -> int.bitwise_and(bits, usage) != 0
  }
}

/// what else the key is for, as object identifiers
pub fn extended_key_usage(cert: Certificate) -> Option(List(String)) {
  use extension <- option.then(extension(cert, "2.5.29.37"))
  der.first(extension.value)
  |> result.try(fn(found) { der.open(found.0, 0x30) })
  |> result.map(list.map(_, fn(each) { der.oid(each.content) }))
  |> option.from_result
}

pub fn is_authority(cert: Certificate) -> Bool {
  case basic_constraint(cert) {
    Some(Constraint(signs_others: True, ..)) -> may(cert, signs_certificates)
    _ -> False
  }
}

pub fn subject_key_id(cert: Certificate) -> Option(BitArray) {
  use extension <- option.then(extension(cert, "2.5.29.14"))
  der.first(extension.value)
  |> result.map(fn(found) { { found.0 }.content })
  |> option.from_result
}

/// which key signed it, and the serial number of that key's certificate
pub fn authority_key_id(
  cert: Certificate,
) -> #(Option(BitArray), Option(BitArray)) {
  let fields =
    extension(cert, "2.5.29.35")
    |> option.to_result(Nil)
    |> result.try(fn(extension) { der.first(extension.value) })
    |> result.try(fn(found) { der.open(found.0, 0x30) })
    |> result.unwrap([])
  let field = fn(tag) {
    list.find(fields, fn(field) { field.tag == tag })
    |> result.map(fn(field) { field.content })
    |> option.from_result
  }
  #(field(0x80), field(0x82))
}

// ---- showing them ----

/// one line for each part, for an X509Certificate's subject and issuer
pub fn show_name(name: Name) -> String {
  name.parts
  |> list.map(fn(part) {
    part
    |> list.map(fn(pair) { pair.0 <> "=" <> escape(pair.1, True) })
    |> string.join(" + ")
  })
  |> string.join("\n")
}

/// the order of RFC 2253, for a name inside an alternative name
fn show_name_backwards(name: Name) -> String {
  name.parts
  |> list.reverse
  |> list.map(fn(part) {
    part
    |> list.map(fn(pair) { pair.0 <> "=" <> escape(pair.1, False) })
    |> string.join("+")
  })
  |> string.join(",")
}

fn escape(text: String, controls: Bool) -> String {
  let codes = string.to_utf_codepoints(text)
  let last = list.length(codes) - 1
  codes
  |> list.index_map(fn(codepoint, index) {
    let char = string.from_utf_codepoints([codepoint])
    case char, string.utf_codepoint_to_int(codepoint) {
      ",", _ | "+", _ | "\"", _ | "\\", _ | "<", _ | ">", _ | ";", _ ->
        "\\" <> char
      "#", _ if index == 0 -> "\\#"
      " ", _ if index == 0 || index == last -> "\\ "
      _, code if controls && code < 32 || controls && code == 127 ->
        "\\" <> string.pad_start(int.to_base16(code), 2, "0")
      _, _ -> char
    }
  })
  |> string.concat
}

/// what else the certificate is for, such as "DNS:example.org, IP Address:::1"
pub fn alternative_names(cert: Certificate) -> Option(String) {
  use extension <- option.then(extension(cert, "2.5.29.17"))
  names_in(extension.value)
  |> result.map(list.map(_, show_general_name))
  |> result.map(string.join(_, ", "))
  |> option.from_result
}

pub fn names_in(value: BitArray) -> Result(List(Der), Nil) {
  use #(outer, _) <- result.try(der.first(value))
  der.open(outer, 0x30)
}

/// where to ask about the one that signed it
pub fn info_access(cert: Certificate) -> Option(String) {
  let shown = {
    use extension <- result.try(
      extension(cert, "1.3.6.1.5.5.7.1.1") |> option.to_result(Nil),
    )
    use #(outer, _) <- result.try(der.first(extension.value))
    use entries <- result.try(der.open(outer, 0x30))
    use entry <- list.try_map(entries)
    case der.open(entry, 0x30) {
      Ok([method, location]) ->
        Ok(
          case der.oid(method.content) {
            "1.3.6.1.5.5.7.48.1" -> "OCSP"
            "1.3.6.1.5.5.7.48.2" -> "CA Issuers"
            oid -> oid
          }
          <> " - "
          <> show_general_name(location),
        )
      _ -> Error(Nil)
    }
  }
  shown |> result.map(string.join(_, "\n")) |> option.from_result
}

fn show_general_name(name: Der) -> String {
  case name.tag {
    0x82 -> "DNS:" <> quoted(name.content, False, "")
    0x81 -> "email:" <> quoted(name.content, False, "")
    0x86 -> "URI:" <> quoted(name.content, False, "")
    0x87 -> "IP Address:" <> show_ip(name.content)
    0x88 -> "Registered ID:" <> der.oid(name.content)
    0xa4 ->
      "DirName:"
      <> case der.first(name.content) |> result.try(fn(n) { name_of(n.0) }) {
        Ok(found) ->
          quoted(bit_array.from_string(show_name_backwards(found)), True, "")
        Error(Nil) -> ""
      }
    0xa0 -> show_other_name(name.content)
    0xa3 -> "X400Name:<unsupported>"
    _ -> "EdiPartyName:<unsupported>"
  }
}

fn name_of(der: Der) -> Result(Name, Nil) {
  name(der)
}

fn show_ip(ip: BitArray) -> String {
  case ip {
    <<a, b, c, d>> ->
      [a, b, c, d] |> list.map(int.to_string) |> string.join(".")
    <<_:bytes-size(16)>> ->
      pairs(ip, []) |> list.map(int.to_base16) |> string.join(":")
    _ -> "<invalid length=" <> int.to_string(bit_array.byte_size(ip)) <> ">"
  }
}

fn pairs(bytes: BitArray, done: List(Int)) -> List(Int) {
  case bytes {
    <<pair:16, rest:bytes>> -> pairs(rest, [pair, ..done])
    _ -> list.reverse(done)
  }
}

fn show_other_name(content: BitArray) -> String {
  let kind = case der.all(content) {
    Ok([oid, Der(tag: 0xa0, content: value, ..)]) -> {
      let value = der.first(value) |> result.map(fn(found) { found.0 })
      case der.oid(oid.content), value {
        "1.3.6.1.5.5.7.8.9", Ok(Der(tag: 0x0c, content:, ..)) ->
          Ok(#("SmtpUTF8Mailbox", True, content))
        "1.3.6.1.5.5.7.8.5", Ok(Der(tag: 0x0c, content:, ..)) ->
          Ok(#("XmppAddr", True, content))
        "1.3.6.1.5.5.7.8.7", Ok(Der(tag: 0x16, content:, ..)) ->
          Ok(#("SRVName", False, content))
        "1.3.6.1.4.1.311.20.2.3", Ok(Der(tag: 0x0c, content:, ..)) ->
          Ok(#("UPN", True, content))
        "1.3.6.1.5.5.7.8.8", Ok(Der(tag: 0x0c, content:, ..)) ->
          Ok(#("NAIRealm", True, content))
        _, _ -> Error(Nil)
      }
    }
    _ -> Error(Nil)
  }
  case kind {
    Ok(#(prefix, unicode, text)) ->
      "othername:" <> quoted(text, unicode, prefix <> ":")
    Error(Nil) -> "othername:<unsupported>"
  }
}

// a name that could be taken for more than one is written as a json string
fn quoted(name: BitArray, unicode: Bool, prefix: String) -> String {
  case is_plain(name, unicode) {
    True -> prefix <> result.unwrap(bit_array.to_string(name), "")
    False -> "\"" <> prefix <> quoted_bytes(name, unicode, <<>>) <> "\""
  }
}

fn is_plain(name: BitArray, unicode: Bool) -> Bool {
  case name {
    <<>> -> True
    // " \ , '
    <<0x22, _:bytes>>
    | <<0x5c, _:bytes>>
    | <<0x2c, _:bytes>>
    | <<0x27, _:bytes>> -> False
    <<byte, _:bytes>> if byte < 32 || byte == 127 -> False
    <<byte, _:bytes>> if byte > 127 && !unicode -> False
    <<_, rest:bytes>> -> is_plain(rest, unicode)
    _ -> True
  }
}

fn quoted_bytes(name: BitArray, unicode: Bool, done: BitArray) -> String {
  case name {
    <<byte, rest:bytes>> -> {
      let shown = case byte {
        0x5c -> <<"\\\\":utf8>>
        0x22 -> <<"\\\"":utf8>>
        _ if byte >= 32 && byte <= 126 && byte != 0x2c -> <<byte>>
        _ if byte > 127 && unicode -> <<byte>>
        _ -> <<
          "\\u00":utf8,
          string.lowercase(string.pad_start(int.to_base16(byte), 2, "0")):utf8,
        >>
      }
      quoted_bytes(rest, unicode, <<done:bits, shown:bits>>)
    }
    _ -> result.unwrap(bit_array.to_string(done), "")
  }
}

/// a number in hex, with as many digits as its bytes have
pub fn hex(number: BitArray) -> String {
  case der.trim_zeros(number) {
    <<>> -> "0"
    bytes -> bit_array.base16_encode(bytes)
  }
}

/// the same without a zero before it
pub fn short_hex(number: BitArray) -> String {
  case hex(number) {
    "0" <> rest if rest != "" -> rest
    digits -> digits
  }
}

/// openssl's name for a curve and nist's, and how many bits it has
pub fn curve(oid: String) -> #(String, Option(String), Int) {
  case oid {
    "1.2.840.10045.3.1.7" -> #("prime256v1", Some("P-256"), 256)
    "1.3.132.0.34" -> #("secp384r1", Some("P-384"), 384)
    "1.3.132.0.35" -> #("secp521r1", Some("P-521"), 521)
    "1.3.132.0.33" -> #("secp224r1", Some("P-224"), 224)
    "1.2.840.10045.3.1.1" -> #("prime192v1", Some("P-192"), 192)
    "1.3.132.0.10" -> #("secp256k1", None, 256)
    "1.3.36.3.3.2.8.1.1.7" -> #("brainpoolP256r1", None, 256)
    "1.3.36.3.3.2.8.1.1.11" -> #("brainpoolP384r1", None, 384)
    "1.3.36.3.3.2.8.1.1.13" -> #("brainpoolP512r1", None, 512)
    _ -> #(oid, None, 0)
  }
}

/// how many bits a key has
pub fn key_bits(key: PublicKey) -> Int {
  case key {
    Rsa(modulus:, ..) ->
      case modulus {
        <<first, _:bytes>> ->
          bit_array.byte_size(modulus)
          * 8
          - 8
          + string.length(int.to_base2(first))
        _ -> 0
      }
    Ec(curve: oid, ..) -> curve(oid).2
    OtherKey(key:, ..) -> bit_array.byte_size(key) * 8
  }
}

/// how much work it takes to break anything that a level of security lets
/// through, as a power of two
pub fn bits_at(level: Int) -> Int {
  case level {
    0 -> 0
    1 -> 80
    2 -> 112
    3 -> 128
    4 -> 192
    _ -> 256
  }
}

/// whether openssl takes a key of this size at a level
pub fn strong_key(key: PublicKey, level: Int) -> Bool {
  case key {
    Rsa(..) -> key_bits(key) >= rsa_bits_at(level)
    Ec(..) -> key_bits(key) >= 2 * bits_at(level)
    OtherKey(algorithm: "1.3.101.112", ..) -> level <= 3
    OtherKey(algorithm: "1.3.101.113", ..) -> level <= 4
    // about as long as the number that it's made with, for dsa
    OtherKey(..) -> key_bits(key) >= rsa_bits_at(level)
  }
}

// where what NIST says of each size reaches the next level
fn rsa_bits_at(level: Int) -> Int {
  case level {
    0 -> 0
    1 -> 919
    2 -> 1962
    3 -> 2670
    4 -> 6944
    _ -> 13_911
  }
}

/// the same kind of number as `bits_at`, and 0 for a digest we don't know
pub fn digest_strength(signature: Signature) -> Int {
  case signature.algorithm {
    "1.2.840.113549.1.1.4" -> 39
    "1.2.840.113549.1.1.5" | "1.2.840.10045.4.1" | "1.2.840.10040.4.3" -> 63
    "1.2.840.113549.1.1.14"
    | "1.2.840.10045.4.3.1"
    | "2.16.840.1.101.3.4.3.1" -> 112
    "1.2.840.113549.1.1.11"
    | "1.2.840.10045.4.3.2"
    | "2.16.840.1.101.3.4.3.2"
    | "1.3.101.112" -> 128
    "1.2.840.113549.1.1.12"
    | "1.2.840.10045.4.3.3"
    | "2.16.840.1.101.3.4.3.3" -> 192
    "1.3.101.113" -> 224
    "1.2.840.113549.1.1.13"
    | "1.2.840.10045.4.3.4"
    | "2.16.840.1.101.3.4.3.4" -> 256
    "1.2.840.113549.1.1.10" -> pss_strength(signature.params)
    _ -> 0
  }
}

fn pss_strength(params: BitArray) -> Int {
  let digest = {
    use #(outer, _) <- result.try(der.first(params))
    use fields <- result.try(der.open(outer, 0x30))
    use hash <- result.try(list.find(fields, fn(each) { each.tag == 0xa0 }))
    use #(algorithm, _) <- result.try(der.first(hash.content))
    algorithm_of(algorithm)
  }
  case digest {
    Ok("2.16.840.1.101.3.4.2.4") -> 112
    Ok("2.16.840.1.101.3.4.2.1") -> 128
    Ok("2.16.840.1.101.3.4.2.2") -> 192
    Ok("2.16.840.1.101.3.4.2.3") -> 256
    // sha1 is what none stands for
    Ok(_) | Error(Nil) -> 63
  }
}

pub fn signature_name(oid: String) -> Option(String) {
  case oid {
    "1.2.840.113549.1.1.4" -> Some("md5WithRSAEncryption")
    "1.2.840.113549.1.1.5" -> Some("sha1WithRSAEncryption")
    "1.2.840.113549.1.1.10" -> Some("rsassaPss")
    "1.2.840.113549.1.1.11" -> Some("sha256WithRSAEncryption")
    "1.2.840.113549.1.1.12" -> Some("sha384WithRSAEncryption")
    "1.2.840.113549.1.1.13" -> Some("sha512WithRSAEncryption")
    "1.2.840.10045.4.1" -> Some("ecdsa-with-SHA1")
    "1.2.840.10045.4.3.2" -> Some("ecdsa-with-SHA256")
    "1.2.840.10045.4.3.3" -> Some("ecdsa-with-SHA384")
    "1.2.840.10045.4.3.4" -> Some("ecdsa-with-SHA512")
    "1.3.101.112" -> Some("ED25519")
    "1.3.101.113" -> Some("ED448")
    _ -> None
  }
}
