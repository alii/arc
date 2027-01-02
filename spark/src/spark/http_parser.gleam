//// reads http/1 messages the way node does, which is how llhttp 9.4 does.
//// `next` gives one event at a time, for javascript to act on before any more
//// is read, and the bytes can come cut up anywhere

import arc/rt/utf8
import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/string

pub type Kind {
  Request
  Response
}

pub type Event {
  MessageBegan
  /// headers that the head has no room for or that follow the body, each name
  /// before its value, and the url
  MoreHeaders(headers: List(BitArray), url: BitArray)
  /// `answer` says what the message's receiver makes of it
  HeadersEnded(head: Head)
  Body(data: BitArray)
  MessageEnded
  /// there's nothing left to read
  Hungry
  /// it's at the first of some headers and wasn't told how many there can be
  LimitWanted
  /// the rest isn't http/1
  Upgraded
  Failed(code: String, reason: String)
}

pub type Head {
  Head(
    major: Int,
    minor: Int,
    /// None for both when some of them came before
    headers: Option(List(BitArray)),
    url: Option(BitArray),
    method: Int,
    status: Int,
    message: BitArray,
    upgrade: Bool,
    keep_alive: Bool,
  )
}

/// what the receiver of a message says once its headers are there
pub type Answer {
  ReadBody
  /// it's the answer to a HEAD request, for one
  NoBody
  /// what follows isn't http/1
  Upgrade
}

pub opaque type Parser {
  Parser(
    kind: Kind,
    // node's bits for what it lets pass
    lenient: Int,
    // how many bytes the start line and headers can have
    max_size: Int,
    // how many names and values together, 0 for any number or -1 if it has
    // to ask
    max_pairs: Int,
    state: State,
    // what was too short to make sense of
    held: BitArray,
    method: Int,
    major: Int,
    minor: Int,
    status: Int,
    message: BitArray,
    url: BitArray,
    flags: Flags,
    upgrade: Bool,
    at_end: AtEnd,
    // how much there is to come of the body, or of this chunk of it
    left: Int,
    // of the start line and headers so far
    size: Int,
    pairs: Int,
    // of this chunk's extensions
    extensions: Int,
    // values and names, newest first
    headers: List(BitArray),
    count: Int,
    // whether any came in a MoreHeaders
    flushed: Bool,
    name: BitArray,
    header: Header,
    value: BitArray,
  )
}

type Flags {
  Flags(
    keep_alive: Bool,
    close: Bool,
    connection_upgrade: Bool,
    upgrade: Bool,
    chunked: Bool,
    content_length: Bool,
    transfer_encoding: Bool,
    trailing: Bool,
    skip_body: Bool,
  )
}

const no_flags =
  Flags(
    keep_alive: False,
    close: False,
    connection_upgrade: False,
    upgrade: False,
    chunked: False,
    content_length: False,
    transfer_encoding: False,
    trailing: False,
    skip_body: False,
  )

// what it means if the stream ends here
type AtEnd {
  BetweenMessages
  EndsMessage
  CutsMessage
}

// the headers that say how to read the message
type Header {
  Other
  Connection
  ContentLength
  TransferEncoding
  UpgradeTo
}

type State {
  BeforeMessage
  StartLine
  Version
  VersionEnd
  Status
  StatusText
  StatusEnd
  BeforeUrl
  Url(part: UrlPart)
  UrlEnd
  BeforeProtocol
  Http2
  BeforeHeaders
  BeforeName
  Name
  NameEnd
  BeforeValue
  Value
  ValueEnd
  HeadersFlushed
  HeadersDone
  WholeBody
  BodyToTheEnd
  ChunkStart
  ChunkSize
  ChunkSizeEnd
  BeforeExtension
  ExtensionName
  ExtensionValue
  Quoted
  QuotedPair
  QuotedEnd
  ChunkData
  ChunkEnd
  MessageDone
  Upgrading
  CleanUp
  Closed
  Broken(code: String, reason: String)
}

type UrlPart {
  UrlStart
  Scheme
  SchemeEnd
  Server
  ServerAfterAt
  Path
  Query
  Fragment
}

type Step =
  #(Event, Parser, BitArray)

const lenient_headers = 1

const lenient_chunked_length = 2

const lenient_keep_alive = 4

const lenient_transfer_encoding = 8

const lenient_version = 16

const lenient_data_after_close = 32

const lenient_optional_lf_after_cr = 64

const lenient_optional_crlf_after_chunk = 128

const lenient_optional_cr_before_lf = 256

const lenient_spaces_after_chunk_size = 512

const lenient_relaxed_values = 1024

const max_extensions = 16_384

const max_count = 32

const biggest = 18_446_744_073_709_551_615

const connect = 5

const pri = 34

const source = 33

const query = 46

/// every method with its number, which is its place among node's methods
pub const methods = [
  #("GET", 1),
  #("POST", 3),
  #("HEAD", 2),
  #("PUT", 4),
  #("DELETE", 0),
  #("CONNECT", 5),
  #("OPTIONS", 6),
  #("TRACE", 7),
  #("COPY", 8),
  #("LOCK", 9),
  #("MKCOL", 10),
  #("MOVE", 11),
  #("PROPFIND", 12),
  #("PROPPATCH", 13),
  #("SEARCH", 14),
  #("UNLOCK", 15),
  #("BIND", 16),
  #("REBIND", 17),
  #("UNBIND", 18),
  #("ACL", 19),
  #("REPORT", 20),
  #("MKACTIVITY", 21),
  #("CHECKOUT", 22),
  #("MERGE", 23),
  #("M-SEARCH", 24),
  #("NOTIFY", 25),
  #("SUBSCRIBE", 26),
  #("UNSUBSCRIBE", 27),
  #("PATCH", 28),
  #("PURGE", 29),
  #("MKCALENDAR", 30),
  #("LINK", 31),
  #("UNLINK", 32),
  #("SOURCE", 33),
  #("PRI", 34),
  #("DESCRIBE", 35),
  #("ANNOUNCE", 36),
  #("SETUP", 37),
  #("PLAY", 38),
  #("PAUSE", 39),
  #("TEARDOWN", 40),
  #("GET_PARAMETER", 41),
  #("SET_PARAMETER", 42),
  #("REDIRECT", 43),
  #("RECORD", 44),
  #("FLUSH", 45),
  #("QUERY", 46),
]

pub fn new(kind: Kind, lenient: Int, max_size: Int) -> Parser {
  Parser(
    kind:,
    lenient:,
    max_size:,
    max_pairs: 0,
    state: BeforeMessage,
    held: <<>>,
    method: 0,
    major: 0,
    minor: 0,
    status: 0,
    message: <<>>,
    url: <<>>,
    flags: no_flags,
    upgrade: False,
    at_end: BetweenMessages,
    left: 0,
    size: 0,
    pairs: 0,
    extensions: 0,
    headers: [],
    count: 0,
    flushed: False,
    name: <<>>,
    header: Other,
    value: <<>>,
  )
}

/// reads on until something happens, and gives back what it didn't read
pub fn next(parser: Parser, data: BitArray, max_pairs: Int) -> Step {
  case parser.held {
    <<>> -> read(Parser(..parser, max_pairs:), data)
    held ->
      read(Parser(..parser, max_pairs:, held: <<>>), <<held:bits, data:bits>>)
  }
}

pub fn answer(parser: Parser, answer: Answer) -> Parser {
  case answer {
    ReadBody -> parser
    NoBody -> Parser(..parser, flags: Flags(..parser.flags, skip_body: True))
    Upgrade ->
      Parser(
        ..parser,
        upgrade: True,
        flags: Flags(..parser.flags, skip_body: True),
      )
  }
}

/// the stream is over
pub fn finish(parser: Parser) -> #(Event, Parser) {
  case parser.state, parser.at_end {
    Broken(..), _ | _, BetweenMessages -> #(Hungry, parser)
    _, EndsMessage ->
      case parser.count {
        0 -> #(MessageEnded, Parser(..parser, at_end: BetweenMessages))
        _ -> flush(parser)
      }
    _, CutsMessage -> #(
      Failed("HPE_INVALID_EOF_STATE", "Invalid EOF state"),
      parser,
    )
  }
}

fn read(p: Parser, data: BitArray) -> Step {
  case p.state {
    BeforeMessage -> before_message(p, data)
    StartLine ->
      case p.kind {
        Request -> method(p, data)
        Response -> protocol(p, data)
      }
    Version -> version(p, data)
    VersionEnd -> version_end(p, data)
    Status -> status(p, data)
    StatusText -> status_text(p, data)
    StatusEnd -> status_end(p, data)
    BeforeUrl -> before_url(p, data)
    Url(part) -> url(p, part, data)
    UrlEnd -> url_end(p, data)
    BeforeProtocol -> before_protocol(p, data)
    Http2 -> http2(p, data)
    BeforeHeaders -> before_headers(p, data)
    BeforeName -> before_name(p, data)
    Name -> name(p, data)
    NameEnd -> name_end(p, data)
    BeforeValue -> before_value(p, data)
    Value -> value(p, data)
    ValueEnd -> value_end(p, data)
    HeadersFlushed -> headers_ended(p, data, None)
    HeadersDone -> headers_done(p, data)
    WholeBody -> body(p, data, MessageDone)
    BodyToTheEnd ->
      case data {
        <<>> -> hold(p, BodyToTheEnd, <<>>)
        _ -> #(Body(data), p, <<>>)
      }
    ChunkStart -> chunk_start(p, data)
    ChunkSize -> chunk_size(p, data)
    ChunkSizeEnd -> chunk_size_end(p, data)
    BeforeExtension -> before_extension(p, data)
    ExtensionName -> extension_name(p, data)
    ExtensionValue -> extension_value(p, data)
    Quoted -> quoted(p, data)
    QuotedPair -> quoted_pair(p, data)
    QuotedEnd -> quoted_end(p, data)
    ChunkData -> body(p, data, ChunkEnd)
    ChunkEnd -> chunk_end(p, data)
    MessageDone -> message_done(p, data)
    Upgrading -> #(Upgraded, Parser(..p, state: CleanUp), data)
    CleanUp -> clean_up(p, data)
    Closed -> closed(p, data)
    Broken(code:, reason:) -> #(Failed(code:, reason:), p, data)
  }
}

// waits for more in this state, with data to read again then
fn hold(p: Parser, state: State, held: BitArray) -> Step {
  #(Hungry, Parser(..p, state:, held:), <<>>)
}

fn fail(p: Parser, rest: BitArray, code: String, reason: String) -> Step {
  let code = "HPE_" <> code
  #(Failed(code:, reason:), Parser(..p, state: Broken(code:, reason:)), rest)
}

fn lenient(p: Parser, bit: Int) -> Bool {
  int.bitwise_and(p.lenient, bit) != 0
}

fn join(start: BitArray, end: BitArray) -> BitArray {
  case start {
    <<>> -> end
    _ -> <<start:bits, end:bits>>
  }
}

// counts bytes of the start line and headers
fn track(
  p: Parser,
  bytes: Int,
  rest: BitArray,
  next: fn(Parser) -> Step,
) -> Step {
  let size = p.size + bytes
  case size >= p.max_size {
    True -> fail(p, rest, "HEADER_OVERFLOW", "Header overflow")
    False -> next(Parser(..p, size:))
  }
}

// --- the start line ---------------------------------------------------------

fn before_message(p: Parser, data: BitArray) -> Step {
  case data {
    <<>> -> hold(p, BeforeMessage, <<>>)
    <<"\r":utf8, rest:bytes>> | <<"\n":utf8, rest:bytes>> ->
      before_message(p, rest)
    _ -> #(
      MessageBegan,
      Parser(
        ..p,
        state: StartLine,
        at_end: CutsMessage,
        url: <<>>,
        message: <<>>,
        headers: [],
        count: 0,
      ),
      data,
    )
  }
}

type Word {
  Word(text: String, number: Int, rest: BitArray)
  // it may still be one of them
  Unfinished
  // the rest from the first byte that none of them has there
  Unknown(rest: BitArray)
}

// the longest of these that data starts with
fn word(data: BitArray, words: List(#(String, Int))) -> Word {
  use best, #(text, number) <- list.fold(words, Unknown(data))
  let found = compare(data, <<text:utf8>>, text, number)
  case best, found {
    Unfinished, _ | _, Unfinished -> Unfinished
    Unknown(a), Unknown(b) ->
      case bit_array.byte_size(b) < bit_array.byte_size(a) {
        True -> found
        False -> best
      }
    Unknown(_), Word(..) -> found
    Word(..), Unknown(_) -> best
    Word(text: a, ..), Word(text: b, ..) ->
      case string.byte_size(b) > string.byte_size(a) {
        True -> found
        False -> best
      }
  }
}

fn compare(
  data: BitArray,
  wanted: BitArray,
  text: String,
  number: Int,
) -> Word {
  case wanted, data {
    <<>>, _ -> Word(text:, number:, rest: data)
    _, <<>> -> Unfinished
    <<a, wanted:bytes>>, <<b, rest:bytes>> if a == b ->
      compare(rest, wanted, text, number)
    _, _ -> Unknown(data)
  }
}

fn method(p: Parser, data: BitArray) -> Step {
  case data {
    <<"GET ":utf8, rest:bytes>> -> before_url(Parser(..p, method: 1), rest)
    <<"POST ":utf8, rest:bytes>> -> before_url(Parser(..p, method: 3), rest)
    _ ->
      case word(data, methods) {
        Unfinished | Word(rest: <<>>, ..) -> hold(p, StartLine, data)
        Word(number: method, rest: <<" ":utf8, rest:bytes>>, ..) ->
          before_url(Parser(..p, method:), rest)
        Word(rest:, ..) ->
          fail(p, rest, "INVALID_METHOD", "Expected space after method")
        Unknown(rest) ->
          fail(p, rest, "INVALID_METHOD", "Invalid method encountered")
      }
  }
}

const protocols = [#("HTTP/", 0), #("RTSP/", 1), #("ICE/", 2)]

fn before_protocol(p: Parser, data: BitArray) -> Step {
  case data {
    <<" ":utf8, rest:bytes>> -> before_protocol(p, rest)
    _ -> protocol(p, data)
  }
}

fn protocol(p: Parser, data: BitArray) -> Step {
  let again = case p.kind {
    Request -> BeforeProtocol
    Response -> StartLine
  }
  case word(data, protocols) {
    Unfinished -> hold(p, again, data)
    Unknown(rest) ->
      fail(p, rest, "INVALID_CONSTANT", "Expected HTTP/, RTSP/ or ICE/")
    Word(number: protocol, rest:, ..) ->
      case method_fits(p, protocol) {
        Ok(Nil) -> version(p, rest)
        Error(reason) ->
          fail(p, <<"/":utf8, rest:bits>>, "INVALID_CONSTANT", reason)
      }
  }
}

fn method_fits(p: Parser, protocol: Int) -> Result(Nil, String) {
  use <- bool.guard(p.kind == Response, Ok(Nil))
  case protocol {
    0 ->
      case p.method <= pri || p.method == query {
        True -> Ok(Nil)
        False -> Error("Invalid method for HTTP/x.x request")
      }
    1 ->
      case p.method {
        1 | 3 | 6 -> Ok(Nil)
        method if method > pri && method <= 45 -> Ok(Nil)
        _ -> Error("Invalid method for RTSP/x.x request")
      }
    _ ->
      case p.method == source {
        True -> Ok(Nil)
        False -> Error("Expected SOURCE method for ICE/x.x request")
      }
  }
}

fn version(p: Parser, data: BitArray) -> Step {
  case data {
    <<major, ".":utf8, minor, rest:bytes>>
      if major >= 0x30 && major <= 0x39 && minor >= 0x30 && minor <= 0x39
    -> {
      let major = major - 0x30
      let minor = minor - 0x30
      let known = case major, minor {
        1, 1 | 1, 0 | 0, 9 | 2, 0 -> True
        _, _ -> lenient(p, lenient_version)
      }
      case known, p.kind {
        False, _ -> fail(p, rest, "INVALID_VERSION", "Invalid HTTP version")
        True, Request -> version_end(Parser(..p, major:, minor:), rest)
        True, Response -> status(Parser(..p, major:, minor:), rest)
      }
    }
    <<>> -> hold(p, Version, data)
    <<major, _:bytes>> if major < 0x30 || major > 0x39 ->
      fail(p, data, "INVALID_VERSION", "Invalid major version")
    <<_>> | <<_, ".":utf8>> -> hold(p, Version, data)
    <<_, ".":utf8, rest:bytes>> ->
      fail(p, rest, "INVALID_VERSION", "Invalid minor version")
    <<_, rest:bytes>> -> fail(p, rest, "INVALID_VERSION", "Expected dot")
    _ -> hold(p, Version, data)
  }
}

fn version_end(p: Parser, data: BitArray) -> Step {
  let reason = "Expected CRLF after version"
  case data {
    _ if p.method == pri -> http2(p, data)
    <<"\r\n":utf8, rest:bytes>> -> before_headers(p, rest)
    <<>> | <<"\r":utf8>> -> hold(p, VersionEnd, data)
    <<"\r":utf8, rest:bytes>> ->
      case lenient(p, lenient_optional_lf_after_cr) {
        True -> before_headers(p, rest)
        False -> fail(p, rest, "STRICT", reason)
      }
    <<"\n":utf8, rest:bytes>> ->
      case lenient(p, lenient_optional_cr_before_lf) {
        True -> before_headers(p, rest)
        False -> fail(p, rest, "INVALID_VERSION", reason)
      }
    _ -> fail(p, data, "INVALID_VERSION", reason)
  }
}

fn http2(p: Parser, data: BitArray) -> Step {
  case word(data, [#("\r\n\r\nSM\r\n\r\n", 0)]) {
    Unfinished -> hold(p, Http2, data)
    Word(rest:, ..) ->
      fail(p, rest, "PAUSED_H2_UPGRADE", "Pause on PRI/Upgrade")
    Unknown(rest) ->
      fail(p, rest, "INVALID_VERSION", "Expected HTTP/2 Connection Preface")
  }
}

fn status(p: Parser, data: BitArray) -> Step {
  case data {
    <<>> -> hold(p, Status, data)
    <<" ":utf8, digits:bytes>> -> {
      let #(count, status) = decimal(digits, 0, 0)
      case digits {
        <<_:bytes-size(3), rest:bytes>> if count >= 3 ->
          status_code_end(Parser(..p, status: first_three(status, count)), rest)
        <<_:bytes-size(count)>> -> hold(p, Status, data)
        <<_:bytes-size(count), rest:bytes>> ->
          fail(p, rest, "INVALID_STATUS", "Invalid status code")
        _ -> hold(p, Status, data)
      }
    }
    _ -> fail(p, data, "INVALID_VERSION", "Expected space after version")
  }
}

fn first_three(number: Int, digits: Int) -> Int {
  case digits > 3 {
    True -> first_three(number / 10, digits - 1)
    False -> number
  }
}

fn status_code_end(p: Parser, data: BitArray) -> Step {
  let p = Parser(..p, state: StatusEnd)
  case data {
    <<" ":utf8, rest:bytes>> -> status_text(p, rest)
    <<>> | <<"\r":utf8, _:bytes>> -> status_end(p, data)
    <<"\n":utf8, rest:bytes>> ->
      case lenient(p, lenient_optional_cr_before_lf) {
        True -> before_headers(p, rest)
        False -> fail(p, rest, "INVALID_STATUS", "Invalid response status")
      }
    _ -> fail(p, data, "INVALID_STATUS", "Invalid response status")
  }
}

fn status_text(p: Parser, data: BitArray) -> Step {
  let count = count_line(data, 0)
  let #(text, rest) = split(data, count)
  use p <- track(p, count, rest)
  let p = Parser(..p, message: join(p.message, text))
  case rest {
    <<>> -> hold(p, StatusText, <<>>)
    <<"\n":utf8, rest:bytes>> ->
      case lenient(p, lenient_optional_cr_before_lf) {
        True -> before_headers(p, rest)
        False ->
          fail(
            p,
            rest,
            "CR_EXPECTED",
            "Missing expected CR after response line",
          )
      }
    _ -> status_end(p, rest)
  }
}

fn status_end(p: Parser, data: BitArray) -> Step {
  case data {
    <<"\r\n":utf8, rest:bytes>> -> before_headers(p, rest)
    <<>> | <<"\r":utf8>> -> hold(p, StatusEnd, data)
    <<"\r":utf8, rest:bytes>> ->
      case lenient(p, lenient_optional_lf_after_cr) {
        True -> before_headers(p, rest)
        False -> fail(p, rest, "STRICT", "Expected LF after CR")
      }
    // the status code was the last there was before
    _ -> status_code_end(p, data)
  }
}

// --- the url ----------------------------------------------------------------

fn before_url(p: Parser, data: BitArray) -> Step {
  case data {
    <<>> -> hold(p, BeforeUrl, <<>>)
    <<" ":utf8, rest:bytes>> -> before_url(p, rest)
    _ if p.method == connect -> url(p, Server, data)
    _ -> url(p, UrlStart, data)
  }
}

fn url(p: Parser, part: UrlPart, data: BitArray) -> Step {
  case scan_url(part, data, 0) {
    UrlGoesOn(part) -> {
      let count = bit_array.byte_size(data)
      use p <- track(p, count, <<>>)
      hold(Parser(..p, url: join(p.url, data)), Url(part), <<>>)
    }
    UrlEnds(count) -> {
      let #(text, rest) = split(data, count)
      use p <- track(p, count, rest)
      url_end(Parser(..p, url: join(p.url, text)), rest)
    }
    UrlWrong(rest, reason) -> fail(p, rest, "INVALID_URL", reason)
  }
}

type UrlScan {
  UrlGoesOn(part: UrlPart)
  UrlEnds(count: Int)
  UrlWrong(rest: BitArray, reason: String)
}

fn scan_url(part: UrlPart, data: BitArray, count: Int) -> UrlScan {
  case data {
    <<>> -> UrlGoesOn(part)
    <<"\t":utf8, rest:bytes>> | <<0x0C, rest:bytes>> ->
      UrlWrong(rest, "Invalid characters in url")
    <<" ":utf8, rest:bytes>>
    | <<"\r":utf8, rest:bytes>>
    | <<"\n":utf8, rest:bytes>> ->
      case part {
        UrlStart | Scheme | SchemeEnd ->
          UrlWrong(rest, "Invalid characters in url")
        _ -> UrlEnds(count)
      }
    <<byte, rest:bytes>> ->
      case url_part(part, byte) {
        Ok(part) -> scan_url(part, rest, count + 1)
        Error(reason) -> UrlWrong(data, reason)
      }
    _ -> UrlGoesOn(part)
  }
}

// the part that the next byte is in
fn url_part(part: UrlPart, byte: Int) -> Result(UrlPart, String) {
  let letter =
    { byte >= 0x41 && byte <= 0x5A } || { byte >= 0x61 && byte <= 0x7A }
  case part, byte {
    Path, 0x3F -> Ok(Query)
    Path, 0x23 | Query, 0x23 -> Ok(Fragment)
    Path, _ if byte > 0x20 && byte < 0x7F -> Ok(Path)
    Path, _ -> Error("Invalid char in url path")
    Query, _ if byte > 0x20 && byte < 0x7F -> Ok(Query)
    Query, _ -> Error("Invalid char in url query")
    Fragment, _ if byte > 0x20 && byte < 0x7F -> Ok(Fragment)
    Fragment, _ -> Error("Invalid char in url fragment start")
    UrlStart, 0x2F | UrlStart, 0x2A -> Ok(Path)
    UrlStart, _ if letter -> Ok(Scheme)
    UrlStart, _ -> Error("Unexpected start char in url")
    Scheme, 0x3A -> Ok(SchemeEnd)
    Scheme, _ if letter -> Ok(Scheme)
    // the second slash of two starts the server
    SchemeEnd, 0x2F -> Ok(ServerAfterAt)
    Scheme, _ | SchemeEnd, _ -> Error("Unexpected char in url schema")
    _, 0x2F -> Ok(Path)
    _, 0x3F -> Ok(Query)
    Server, 0x40 -> Ok(ServerAfterAt)
    ServerAfterAt, 0x40 -> Error("Double @ in url")
    _, _ ->
      case letter || is_server_byte(byte) {
        True -> Ok(Server)
        False -> Error("Unexpected char in url server")
      }
  }
}

fn is_server_byte(byte: Int) -> Bool {
  case byte {
    // - _ . ! ~ * ' ( ) % ; : & = + $ , [ ]
    0x2D | 0x5F | 0x2E | 0x21 | 0x7E | 0x2A | 0x27 | 0x28 | 0x29 -> True
    0x25 | 0x3B | 0x3A | 0x26 | 0x3D | 0x2B | 0x24 | 0x2C | 0x5B | 0x5D -> True
    _ -> byte >= 0x30 && byte <= 0x39
  }
}

fn url_end(p: Parser, data: BitArray) -> Step {
  case data {
    <<" ":utf8, rest:bytes>> -> before_protocol(p, rest)
    <<"\r\n":utf8, rest:bytes>> ->
      before_headers(Parser(..p, major: 0, minor: 9), rest)
    <<>> | <<"\r":utf8>> -> hold(p, UrlEnd, data)
    <<"\r":utf8, rest:bytes>> -> fail(p, rest, "INVALID_URL", "Expected CRLF")
    <<_, rest:bytes>> ->
      case lenient(p, lenient_optional_cr_before_lf) {
        True -> before_headers(Parser(..p, major: 0, minor: 9), rest)
        False ->
          fail(p, rest, "CR_EXPECTED", "Missing expected CR after request line")
      }
    _ -> hold(p, UrlEnd, data)
  }
}

// --- headers ----------------------------------------------------------------

fn before_headers(p: Parser, data: BitArray) -> Step {
  case data {
    <<>> -> hold(p, BeforeHeaders, <<>>)
    <<" ":utf8, rest:bytes>> ->
      case lenient(p, lenient_headers) {
        True -> before_name(p, rest)
        False ->
          fail(p, rest, "UNEXPECTED_SPACE", "Unexpected space after start line")
      }
    _ -> before_name(p, data)
  }
}

fn before_name(p: Parser, data: BitArray) -> Step {
  case data {
    <<"\r\n":utf8, rest:bytes>> -> headers_end(p, rest)
    <<>> | <<"\r":utf8>> -> hold(p, BeforeName, data)
    <<"\r":utf8, rest:bytes>> ->
      case lenient(p, lenient_optional_lf_after_cr) {
        True -> headers_end(p, rest)
        False -> fail(p, rest, "STRICT", "Expected LF after headers")
      }
    <<"\n":utf8, rest:bytes>> ->
      case lenient(p, lenient_optional_cr_before_lf) {
        True -> headers_end(p, rest)
        False ->
          fail(p, rest, "INVALID_HEADER_TOKEN", "Invalid header field char")
      }
    <<":":utf8, _:bytes>> ->
      fail(p, data, "INVALID_HEADER_TOKEN", "Invalid header token")
    _ -> {
      let p = Parser(..p, name: <<>>, value: <<>>, count: p.count + 1)
      case p.count == max_count {
        True -> {
          let #(event, p) = flush(p)
          #(event, Parser(..p, count: 1, state: Name), data)
        }
        False -> name(p, data)
      }
    }
  }
}

fn flush(p: Parser) -> #(Event, Parser) {
  #(
    MoreHeaders(headers: list.reverse(p.headers), url: p.url),
    Parser(..p, headers: [], count: 0, url: <<>>, flushed: True),
  )
}

fn name(p: Parser, data: BitArray) -> Step {
  let count = count_token(data, 0)
  let #(text, rest) = split(data, count)
  use p <- track(p, count, rest)
  let p = Parser(..p, name: join(p.name, text))
  case rest {
    <<>> -> hold(p, Name, <<>>)
    _ -> name_end(Parser(..p, header: header(p.name)), rest)
  }
}

fn name_end(p: Parser, data: BitArray) -> Step {
  case data {
    <<":":utf8, _:bytes>> if p.max_pairs < 0 && p.kind == Request -> #(
      LimitWanted,
      Parser(..p, state: NameEnd),
      data,
    )
    <<":":utf8, rest:bytes>> -> {
      use p <- count_header(p, rest)
      let length_matters = !lenient(p, lenient_chunked_length)
      case p.header {
        TransferEncoding if p.flags.content_length && length_matters ->
          fail(
            p,
            rest,
            "INVALID_TRANSFER_ENCODING",
            "Transfer-Encoding can't be present with Content-Length",
          )
        ContentLength if p.flags.transfer_encoding && length_matters ->
          fail(
            p,
            rest,
            "INVALID_CONTENT_LENGTH",
            "Content-Length can't be present with Transfer-Encoding",
          )
        _ -> before_value(p, rest)
      }
    }
    <<>> -> hold(p, NameEnd, <<>>)
    <<" ":utf8, rest:bytes>> if p.header != Other ->
      case lenient(p, lenient_headers) {
        True -> name_end(p, rest)
        False ->
          fail(p, rest, "INVALID_HEADER_TOKEN", "Invalid header field char")
      }
    _ -> fail(p, data, "INVALID_HEADER_TOKEN", "Invalid header token")
  }
}

// only requests have a limit
fn count_header(p: Parser, rest: BitArray, next: fn(Parser) -> Step) -> Step {
  let pairs = case p.kind {
    Request -> p.pairs + 2
    Response -> 0
  }
  case p.max_pairs > 0 && pairs > p.max_pairs {
    True -> fail(p, rest, "HEADER_OVERFLOW", "Header overflow")
    False -> next(Parser(..p, pairs:))
  }
}

fn header(name: BitArray) -> Header {
  case bit_array.byte_size(name) {
    7 | 10 | 14 | 16 | 17 ->
      case lowercase(name) {
        "connection" | "proxy-connection" -> Connection
        "content-length" -> ContentLength
        "transfer-encoding" -> TransferEncoding
        "upgrade" -> UpgradeTo
        _ -> Other
      }
    _ -> Other
  }
}

fn lowercase(text: BitArray) -> String {
  case bit_array.to_string(text) {
    Ok(text) -> utf8.lowercase(text)
    Error(Nil) -> ""
  }
}

fn before_value(p: Parser, data: BitArray) -> Step {
  case data {
    <<" ":utf8, rest:bytes>> | <<"\t":utf8, rest:bytes>> ->
      before_value(p, rest)
    <<>> | <<"\r":utf8>> | <<"\r\n":utf8>> -> hold(p, BeforeValue, data)
    <<"\r\n":utf8, rest:bytes>> -> before_folded_value(p, rest)
    <<"\r":utf8, rest:bytes>> ->
      case lenient(p, lenient_headers) {
        True -> before_folded_value(p, rest)
        False -> fail(p, rest, "STRICT", "Expected LF after CR")
      }
    <<"\n":utf8, rest:bytes>> ->
      case lenient(p, lenient_optional_cr_before_lf), rest {
        True, <<>> -> hold(p, BeforeValue, data)
        True, _ -> before_folded_value(p, rest)
        False, _ ->
          fail(p, rest, "INVALID_HEADER_TOKEN", "Invalid header value char")
      }
    _ -> value_start(p, data)
  }
}

// a line that starts with a space goes on with the value
fn before_folded_value(p: Parser, data: BitArray) -> Step {
  case data {
    <<" ":utf8, rest:bytes>> | <<"\t":utf8, rest:bytes>> ->
      case lenient(p, lenient_headers) {
        True -> before_value(p, rest)
        False ->
          fail(p, rest, "INVALID_HEADER_TOKEN", "Invalid header value char")
      }
    _ ->
      case p.header {
        ContentLength ->
          fail(p, data, "INVALID_CONTENT_LENGTH", "Empty Content-Length")
        TransferEncoding ->
          fail(p, data, "INVALID_TRANSFER_ENCODING", "Empty Transfer-Encoding")
        _ -> before_name(keep_header(p), data)
      }
  }
}

fn value_start(p: Parser, data: BitArray) -> Step {
  let flags = p.flags
  case p.header {
    Other | Connection -> value(p, data)
    UpgradeTo -> value(Parser(..p, flags: Flags(..flags, upgrade: True)), data)
    ContentLength if flags.content_length ->
      fail(p, data, "UNEXPECTED_CONTENT_LENGTH", "Duplicate Content-Length")
    ContentLength -> value(p, data)
    TransferEncoding ->
      case flags.chunked && !anything_after_chunked(p) {
        True -> wrong_transfer_encoding(p, split(data, 1).1)
        False -> {
          let flags = Flags(..flags, transfer_encoding: True, chunked: False)
          value(Parser(..p, flags:), data)
        }
      }
  }
}

fn anything_after_chunked(p: Parser) -> Bool {
  p.kind == Response || lenient(p, lenient_transfer_encoding)
}

fn wrong_transfer_encoding(p: Parser, rest: BitArray) -> Step {
  fail(
    p,
    rest,
    "INVALID_TRANSFER_ENCODING",
    "Invalid `Transfer-Encoding` header value",
  )
}

fn value(p: Parser, data: BitArray) -> Step {
  let count = case p.lenient {
    0 -> count_value(data, 0)
    _ ->
      case lenient(p, lenient_headers), lenient(p, lenient_relaxed_values) {
        True, _ -> count_line(data, 0)
        False, True -> count_relaxed(data, 0)
        False, False -> count_value(data, 0)
      }
  }
  let #(text, rest) = split(data, count)
  use p <- track(p, count, rest)
  let p = Parser(..p, value: join(p.value, text))
  case rest {
    <<>> -> hold(p, Value, <<>>)
    <<"\r":utf8, _:bytes>> | <<"\n":utf8, _:bytes>> -> {
      use p <- apply_length(p, rest)
      value_end(p, rest)
    }
    _ -> {
      use p <- apply_length(p, rest)
      fail(p, rest, "INVALID_HEADER_TOKEN", "Invalid header value char")
    }
  }
}

fn value_end(p: Parser, data: BitArray) -> Step {
  case data {
    <<"\r\n":utf8>> | <<"\r":utf8>> | <<"\n":utf8>> -> hold(p, ValueEnd, data)
    <<"\r\n":utf8, rest:bytes>> -> value_line_end(p, rest)
    <<"\r":utf8, rest:bytes>> ->
      fail(p, rest, "LF_EXPECTED", "Missing expected LF after header value")
    <<_, rest:bytes>> ->
      case
        lenient(p, lenient_optional_cr_before_lf) || lenient(p, lenient_headers)
      {
        True -> value_line_end(p, rest)
        False ->
          fail(p, data, "CR_EXPECTED", "Missing expected CR after header value")
      }
    _ -> hold(p, ValueEnd, data)
  }
}

fn value_line_end(p: Parser, data: BitArray) -> Step {
  case data {
    <<" ":utf8, _:bytes>> | <<"\t":utf8, _:bytes>> ->
      case lenient(p, lenient_headers) {
        True -> value(p, data)
        False ->
          fail(
            p,
            data,
            "INVALID_HEADER_TOKEN",
            "Unexpected whitespace after header value",
          )
      }
    _ ->
      case p.header {
        Other | UpgradeTo | ContentLength -> before_name(keep_header(p), data)
        Connection -> before_name(keep_header(connection(p)), data)
        TransferEncoding ->
          case encodings(p.value) {
            ChunkedLast -> {
              let flags = Flags(..p.flags, chunked: True)
              before_name(keep_header(Parser(..p, flags:)), data)
            }
            ChunkedBefore ->
              case anything_after_chunked(p) {
                True -> before_name(keep_header(p), data)
                // just after the comma
                False ->
                  <<after_chunked(p.value):bits, "\r\n":utf8, data:bits>>
                  |> wrong_transfer_encoding(p, _)
              }
            NotChunked -> before_name(keep_header(p), data)
          }
      }
  }
}

// what follows the first "chunked" and its comma
fn after_chunked(value: BitArray) -> BitArray {
  let #(token, rest) = split(value, count_to_comma(value, 0))
  case rest {
    <<_, rest:bytes>> ->
      case tokens(token) {
        ["chunked"] -> rest
        _ -> after_chunked(rest)
      }
    _ -> rest
  }
}

fn count_to_comma(value: BitArray, count: Int) -> Int {
  case value {
    <<",":utf8, _:bytes>> -> count
    <<_, rest:bytes>> -> count_to_comma(rest, count + 1)
    _ -> count
  }
}

fn keep_header(p: Parser) -> Parser {
  Parser(..p, headers: [trim_end(p.value), p.name, ..p.headers])
}

fn trim_end(text: BitArray) -> BitArray {
  let size = bit_array.byte_size(text) - 1
  case text {
    <<start:bytes-size(size), " ":utf8>>
    | <<start:bytes-size(size), "\t":utf8>> -> trim_end(start)
    _ -> text
  }
}

// reads a Content-Length. Any other value goes through as it is
fn apply_length(p: Parser, rest: BitArray, next: fn(Parser) -> Step) -> Step {
  use <- bool.lazy_guard(p.header != ContentLength, fn() { next(p) })
  let #(count, left) = decimal(p.value, 0, 0)
  let #(_, after) = split(p.value, count)
  let wrong = fn(reason) {
    fail(p, <<after:bits, rest:bits>>, "INVALID_CONTENT_LENGTH", reason)
  }
  case trim_end(after), left > biggest {
    _, True -> wrong("Content-Length overflow")
    <<>>, False -> {
      let flags = Flags(..p.flags, content_length: True)
      next(Parser(..p, left:, flags:))
    }
    _, False -> wrong("Invalid character in Content-Length")
  }
}

fn connection(p: Parser) -> Parser {
  let flags = {
    use flags, token <- list.fold(tokens(p.value), p.flags)
    case token {
      "close" -> Flags(..flags, close: True)
      "keep-alive" -> Flags(..flags, keep_alive: True)
      "upgrade" -> Flags(..flags, connection_upgrade: True)
      // close counts also with something after it
      "close " <> _ | "close\t" <> _ -> Flags(..flags, close: True)
      _ -> flags
    }
  }
  Parser(..p, flags:)
}

fn tokens(value: BitArray) -> List(String) {
  lowercase(value)
  |> utf8.split(",", bit_array.byte_size(value) + 1)
  |> list.map(utf8.trim_js_ws)
}

type Encodings {
  ChunkedLast
  ChunkedBefore
  NotChunked
}

fn encodings(value: BitArray) -> Encodings {
  case list.reverse(tokens(value)) {
    ["chunked", ..before] ->
      case list.contains(before, "chunked") {
        True -> ChunkedBefore
        False -> ChunkedLast
      }
    tokens ->
      case list.contains(tokens, "chunked") {
        True -> ChunkedBefore
        False -> NotChunked
      }
  }
}

fn headers_end(p: Parser, rest: BitArray) -> Step {
  use <- bool.lazy_guard(p.flags.trailing, fn() {
    message_done(Parser(..p, size: 0), rest)
  })
  // a response only says what it supports, until it's a 101
  let upgrade = case p.flags.upgrade && p.flags.connection_upgrade {
    True -> p.kind == Request || p.status == 101
    False -> p.kind == Request && p.method == connect
  }
  let p = Parser(..p, upgrade:, size: 0, pairs: 0)
  case p.flushed {
    True -> {
      let #(event, p) = flush(p)
      #(event, Parser(..p, state: HeadersFlushed), rest)
    }
    False ->
      Parser(..p, headers: [], count: 0)
      |> headers_ended(rest, Some(list.reverse(p.headers)))
  }
}

fn headers_ended(
  p: Parser,
  rest: BitArray,
  headers: Option(List(BitArray)),
) -> Step {
  let head =
    Head(
      major: p.major,
      minor: p.minor,
      headers:,
      url: option.map(headers, fn(_headers) { p.url }),
      method: p.method,
      status: p.status,
      message: p.message,
      upgrade: p.upgrade,
      keep_alive: keeps_alive(p),
    )
  #(HeadersEnded(head), Parser(..p, state: HeadersDone), rest)
}

fn needs_end(p: Parser) -> Bool {
  let flags = p.flags
  case p.kind, p.status {
    Request, _ | _, 204 | _, 304 -> False
    Response, status if status >= 100 && status < 200 -> False
    Response, _ if flags.skip_body -> False
    Response, _ if flags.transfer_encoding && !flags.chunked -> True
    Response, _ -> !flags.chunked && !flags.content_length
  }
}

fn keeps_alive(p: Parser) -> Bool {
  let wanted = case p.major > 0 && p.minor > 0 {
    True -> !p.flags.close
    False -> p.flags.keep_alive
  }
  wanted && !needs_end(p)
}

// --- the body ---------------------------------------------------------------

fn headers_done(p: Parser, rest: BitArray) -> Step {
  let flags = p.flags
  let has_body = flags.chunked || p.left > 0
  let switches =
    p.upgrade && { p.method == connect || flags.skip_body || !has_body }
  let switched = p.kind == Response && p.status == 101
  let bodiless =
    flags.skip_body
    || p.kind == Response
    && list.contains([100, 102, 103, 204, 304], p.status)
  let ends = fn(state) { #(MessageEnded, Parser(..p, state:), rest) }
  let to_the_end = fn() {
    Parser(..p, state: BodyToTheEnd, at_end: EndsMessage)
    |> read(rest)
  }
  case Nil {
    _ if switches || switched -> ends(Upgrading)
    _ if bodiless -> ends(CleanUp)
    _ if flags.chunked -> chunk_start(p, rest)
    _ if flags.transfer_encoding ->
      case anything_after_chunked(p) || lenient(p, lenient_chunked_length) {
        True -> to_the_end()
        False ->
          fail(
            p,
            rest,
            "INVALID_TRANSFER_ENCODING",
            "Request has invalid `Transfer-Encoding`",
          )
      }
    _ if flags.content_length && p.left > 0 -> body(p, rest, MessageDone)
    _ if flags.content_length -> ends(CleanUp)
    _ ->
      case needs_end(p) {
        True -> to_the_end()
        False -> ends(CleanUp)
      }
  }
}

fn body(p: Parser, data: BitArray, next: State) -> Step {
  let here = case next {
    MessageDone -> WholeBody
    _ -> ChunkData
  }
  case data, bit_array.byte_size(data) {
    <<>>, _ -> hold(p, here, <<>>)
    _, size if size < p.left -> #(
      Body(data),
      Parser(..p, state: here, left: p.left - size),
      <<>>,
    )
    _, _ -> {
      let #(data, rest) = split(data, p.left)
      #(Body(data), Parser(..p, state: next, left: 0), rest)
    }
  }
}

fn chunk_start(p: Parser, data: BitArray) -> Step {
  case data {
    <<>> -> hold(p, ChunkStart, <<>>)
    <<byte, _:bytes>> ->
      case hex_digit(byte) {
        Some(_) -> chunk_size(Parser(..p, left: 0), data)
        None ->
          fail(p, data, "INVALID_CHUNK_SIZE", "Invalid character in chunk size")
      }
    _ -> hold(p, ChunkStart, <<>>)
  }
}

fn chunk_size(p: Parser, data: BitArray) -> Step {
  case data {
    <<>> -> hold(p, ChunkSize, <<>>)
    <<byte, rest:bytes>> ->
      case hex_digit(byte) {
        None -> chunk_size_end(p, data)
        Some(digit) -> {
          let left = p.left * 16 + digit
          case left > biggest {
            True -> fail(p, rest, "INVALID_CHUNK_SIZE", "Chunk size overflow")
            False -> chunk_size(Parser(..p, left:), rest)
          }
        }
      }
    _ -> hold(p, ChunkSize, <<>>)
  }
}

fn chunk_size_end(p: Parser, data: BitArray) -> Step {
  let wrong = "Invalid character in chunk size"
  case data {
    <<"\r":utf8, _:bytes>> | <<>> -> chunk_line_end(p, data, "chunk size")
    <<"\n":utf8, _:bytes>> -> chunk_line_end(p, data, "chunk size")
    <<";":utf8, rest:bytes>> -> before_extension(p, rest)
    <<" ":utf8, rest:bytes>> | <<"\t":utf8, rest:bytes>> ->
      case lenient(p, lenient_spaces_after_chunk_size) {
        True -> chunk_size_end(p, rest)
        False -> fail(p, rest, "INVALID_CHUNK_SIZE", wrong)
      }
    _ -> fail(p, data, "INVALID_CHUNK_SIZE", wrong)
  }
}

fn chunk_line_end(p: Parser, data: BitArray, after: String) -> Step {
  case data {
    <<"\r\n":utf8, rest:bytes>> -> chunk_ready(p, rest)
    <<>> | <<"\r":utf8>> -> hold(p, ChunkSizeEnd, data)
    <<"\r":utf8, rest:bytes>> ->
      case lenient(p, lenient_optional_lf_after_cr) {
        True -> chunk_ready(p, rest)
        False -> fail(p, rest, "STRICT", "Expected LF after chunk size")
      }
    <<_, rest:bytes>> ->
      case lenient(p, lenient_optional_cr_before_lf) {
        True -> chunk_ready(p, rest)
        False ->
          fail(p, rest, "CR_EXPECTED", "Missing expected CR after " <> after)
      }
    _ -> hold(p, ChunkSizeEnd, data)
  }
}

fn chunk_ready(p: Parser, rest: BitArray) -> Step {
  let p = Parser(..p, size: 0, extensions: 0)
  case p.left {
    0 ->
      Parser(..p, flags: Flags(..p.flags, trailing: True)) |> before_name(rest)
    _ -> body(p, rest, ChunkEnd)
  }
}

fn chunk_end(p: Parser, data: BitArray) -> Step {
  case data {
    <<"\r\n":utf8, rest:bytes>> -> chunk_start(Parser(..p, size: 0), rest)
    <<>> | <<"\r":utf8>> -> hold(p, ChunkEnd, data)
    <<"\n":utf8, rest:bytes>> ->
      case lenient(p, lenient_optional_cr_before_lf) {
        True -> chunk_start(Parser(..p, size: 0), rest)
        False ->
          fail(p, rest, "CR_EXPECTED", "Missing expected CR after chunk data")
      }
    _ ->
      case lenient(p, lenient_optional_crlf_after_chunk) {
        True -> chunk_start(Parser(..p, size: 0), data)
        False -> fail(p, data, "STRICT", "Expected LF after chunk data")
      }
  }
}

fn message_done(p: Parser, rest: BitArray) -> Step {
  case p.count, p.upgrade {
    0, True -> #(MessageEnded, Parser(..p, state: Upgrading, pairs: 0), rest)
    0, False -> #(MessageEnded, Parser(..p, state: CleanUp, pairs: 0), rest)
    _, _ -> {
      let #(event, p) = flush(p)
      #(event, Parser(..p, state: MessageDone), rest)
    }
  }
}

fn clean_up(p: Parser, rest: BitArray) -> Step {
  let again = keeps_alive(p) || lenient(p, lenient_keep_alive)
  let p = Parser(..p, flags: no_flags, at_end: BetweenMessages, left: 0)
  case again {
    True -> before_message(p, rest)
    False -> closed(p, rest)
  }
}

fn closed(p: Parser, data: BitArray) -> Step {
  case data {
    <<>> -> hold(p, Closed, <<>>)
    <<"\r":utf8, rest:bytes>> | <<"\n":utf8, rest:bytes>> -> closed(p, rest)
    <<_, rest:bytes>> ->
      case lenient(p, lenient_data_after_close) {
        True -> hold(p, Closed, <<>>)
        False ->
          fail(p, rest, "CLOSED_CONNECTION", "Data after `Connection: close`")
      }
    _ -> hold(p, Closed, <<>>)
  }
}

// --- chunk extensions, which are checked and not told of --------------------

fn extend(
  p: Parser,
  bytes: Int,
  rest: BitArray,
  next: fn(Parser) -> Step,
) -> Step {
  let extensions = p.extensions + bytes
  case extensions > max_extensions {
    True ->
      fail(p, rest, "CHUNK_EXTENSIONS_OVERFLOW", "Chunk extensions overflow")
    False -> next(Parser(..p, extensions:))
  }
}

fn before_extension(p: Parser, data: BitArray) -> Step {
  case data {
    <<>> -> hold(p, BeforeExtension, <<>>)
    <<" ":utf8, rest:bytes>> | <<"\r":utf8, rest:bytes>> ->
      fail(p, rest, "STRICT", "Invalid character in chunk extensions")
    _ -> extension_name(p, data)
  }
}

fn extension_name(p: Parser, data: BitArray) -> Step {
  let count = count_token(data, 0)
  let #(_, rest) = split(data, count)
  use p <- extend(p, count, rest)
  case rest {
    <<>> -> hold(p, ExtensionName, <<>>)
    <<"=":utf8, rest:bytes>> -> extension_value(p, rest)
    _ -> extension_end(p, rest, "chunk extension name", "extensions name")
  }
}

fn extension_value(p: Parser, data: BitArray) -> Step {
  let count = count_token(data, 0)
  let #(_, rest) = split(data, count)
  use p <- extend(p, count, rest)
  case rest {
    <<>> -> hold(p, ExtensionValue, <<>>)
    <<"\"":utf8, rest:bytes>> -> quoted(p, rest)
    _ -> extension_end(p, rest, "chunk extension value", "extensions value")
  }
}

fn extension_end(p: Parser, data: BitArray, end: String, name: String) -> Step {
  case data {
    <<";":utf8, rest:bytes>> -> before_extension(p, rest)
    <<"\r":utf8, _:bytes>> | <<"\n":utf8, _:bytes>> ->
      chunk_line_end(p, data, end)
    _ -> fail(p, data, "STRICT", "Invalid character in chunk " <> name)
  }
}

fn quoted(p: Parser, data: BitArray) -> Step {
  let count = count_quoted(data, 0)
  let #(_, rest) = split(data, count)
  use p <- extend(p, count, rest)
  case rest {
    <<>> -> hold(p, Quoted, <<>>)
    <<"\"":utf8, rest:bytes>> -> quoted_end(p, rest)
    <<"\\":utf8, rest:bytes>> -> quoted_pair(p, rest)
    _ ->
      fail(
        p,
        rest,
        "STRICT",
        "Invalid character in chunk extensions quoted value",
      )
  }
}

fn quoted_pair(p: Parser, data: BitArray) -> Step {
  case data, count_value(data, 0) {
    <<>>, _ -> hold(p, QuotedPair, <<>>)
    _, 0 ->
      fail(
        p,
        data,
        "STRICT",
        "Invalid quoted-pair in chunk extensions quoted value",
      )
    _, _ -> {
      let #(_, rest) = split(data, 1)
      use p <- extend(p, 2, rest)
      quoted(p, rest)
    }
  }
}

fn quoted_end(p: Parser, data: BitArray) -> Step {
  case data {
    <<>> -> hold(p, QuotedEnd, <<>>)
    _ ->
      extension_end(p, data, "chunk extension value", "extensions quote value")
  }
}

// --- bytes ------------------------------------------------------------------

fn split(data: BitArray, at: Int) -> #(BitArray, BitArray) {
  case data {
    <<start:bytes-size(at), rest:bytes>> -> #(start, rest)
    _ -> #(data, <<>>)
  }
}

fn hex_digit(byte: Int) -> Option(Int) {
  case byte {
    _ if byte >= 0x30 && byte <= 0x39 -> Some(byte - 0x30)
    _ if byte >= 0x41 && byte <= 0x46 -> Some(byte - 0x37)
    _ if byte >= 0x61 && byte <= 0x66 -> Some(byte - 0x57)
    _ -> None
  }
}

// how many digits data starts with and what number they make
fn decimal(data: BitArray, count: Int, number: Int) -> #(Int, Int) {
  case data {
    <<digit, rest:bytes>> if digit >= 0x30 && digit <= 0x39 ->
      decimal(rest, count + 1, number * 10 + digit - 0x30)
    _ -> #(count, number)
  }
}

// up to the end of the line
fn count_line(data: BitArray, count: Int) -> Int {
  case data {
    <<"\r":utf8, _:bytes>> | <<"\n":utf8, _:bytes>> -> count
    <<_, rest:bytes>> -> count_line(rest, count + 1)
    _ -> count
  }
}

fn count_value(data: BitArray, count: Int) -> Int {
  case data {
    <<byte, rest:bytes>> if byte >= 0x20 && byte != 0x7F || byte == 0x09 ->
      count_value(rest, count + 1)
    _ -> count
  }
}

fn count_relaxed(data: BitArray, count: Int) -> Int {
  case data {
    <<byte, rest:bytes>> if byte != 0 && byte != 0x0D && byte != 0x0A ->
      count_relaxed(rest, count + 1)
    _ -> count
  }
}

fn count_quoted(data: BitArray, count: Int) -> Int {
  case data {
    <<byte, rest:bytes>>
      if byte >= 0x20
      && byte != 0x7F
      && byte != 0x22
      && byte != 0x5C
      || byte == 0x09
    -> count_quoted(rest, count + 1)
    _ -> count
  }
}

// §5.6.2 of rfc 9110
fn count_token(data: BitArray, count: Int) -> Int {
  case data {
    <<byte, rest:bytes>>
      if byte >= 0x61
      && byte <= 0x7A
      || byte >= 0x41
      && byte <= 0x5A
      || byte == 0x2D
      || byte >= 0x30
      && byte <= 0x39
    -> count_token(rest, count + 1)
    <<byte, rest:bytes>> ->
      case byte {
        // ! # $ % & ' * + . ^ _ ` | ~
        0x21 | 0x23 | 0x24 | 0x25 | 0x26 | 0x27 | 0x2A ->
          count_token(rest, count + 1)
        0x2B | 0x2E | 0x5E | 0x5F | 0x60 | 0x7C | 0x7E ->
          count_token(rest, count + 1)
        _ -> count
      }
    _ -> count
  }
}
