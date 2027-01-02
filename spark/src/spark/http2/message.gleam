//// What HTTP says about the headers and the length of a message that comes in
//// on a stream of HTTP/2. The rules and their order are nghttp2's.

import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import spark/http2/hpack.{type Header, Header}

pub opaque type Message {
  Message(
    /// the headers seen so far that can come only once
    seen: List(BitArray),
    /// set once a header without a colon came: none with one can follow
    plain: Bool,
    method: Method,
    path: Path,
    /// the scheme is http or https
    web: Bool,
    status: Option(Int),
    length: Option(Int),
    received: Int,
    /// there has been a response in the hundreds, and the real one follows
    more_to_come: Bool,
    priority: Option(Priority),
  )
}

type Method {
  Connect
  Head
  Options
  OtherMethod
}

type Path {
  Absolute
  Asterisk
  OtherPath
}

pub type Priority {
  /// 0 is the most urgent and 7 the least
  Priority(urgency: Int, incremental: Bool)
  /// there was a header, and it made no sense
  BadPriority
}

pub type Kind {
  Request(
    /// whether `:protocol` is allowed
    protocols: Bool,
    /// whether the other side asks for it, and this isn't about a push
    ours: Bool,
  )
  Response
}

pub type Verdict {
  Keep
  Leave
  Bad
}

pub fn new() -> Message {
  Message(
    seen: [],
    plain: False,
    method: OtherMethod,
    path: OtherPath,
    web: False,
    status: None,
    length: None,
    received: 0,
    more_to_come: False,
    priority: None,
  )
}

pub fn expects_more(message: Message) -> Bool {
  message.more_to_come
}

pub fn priority(message: Message) -> Option(Priority) {
  message.priority
}

/// A response depends on the method of the request we sent.
pub fn requested(message: Message, headers: List(Header)) -> Message {
  let method =
    list.find_map(headers, fn(header) {
      case header.name == <<":method":utf8>> {
        True -> Ok(method(header.value))
        False -> Error(Nil)
      }
    })
  case method {
    Ok(Connect as method) | Ok(Head as method) -> Message(..message, method:)
    Ok(Options) | Ok(OtherMethod) | Error(Nil) -> message
  }
}

fn method(value: BitArray) -> Method {
  case value {
    <<"CONNECT":utf8>> -> Connect
    <<"HEAD":utf8>> -> Head
    <<"OPTIONS":utf8>> -> Options
    _ -> OtherMethod
  }
}

// ---- one header ----

pub fn read(
  message: Message,
  header: Header,
  kind: Kind,
  trailer: Bool,
  lax_spaces: Bool,
) -> #(Verdict, Message) {
  let Header(name:, value:, ..) = header
  case name {
    <<>> -> #(Leave, Message(..message, plain: True))
    <<":", _:bytes>> if trailer || message.plain -> #(Bad, message)
    <<":", _:bytes>> -> read_pseudo(message, name, value, kind, lax_spaces)
    _ -> {
      let message = Message(..message, plain: True)
      case check_name(name) {
        Keep -> read_plain(message, name, value, kind, trailer, lax_spaces)
        verdict -> #(verdict, message)
      }
    }
  }
}

fn once(
  message: Message,
  name: BitArray,
  value: BitArray,
  next: fn(Message) -> #(Verdict, Message),
) -> #(Verdict, Message) {
  case value == <<>> || list.contains(message.seen, name) {
    True -> #(Bad, message)
    False -> next(Message(..message, seen: [name, ..message.seen]))
  }
}

fn read_pseudo(
  message: Message,
  name: BitArray,
  value: BitArray,
  kind: Kind,
  lax_spaces: Bool,
) -> #(Verdict, Message) {
  case name, kind {
    <<":status":utf8>>, Response -> {
      use message <- once(message, name, value)
      case status(value) {
        Ok(101) | Error(Nil) -> #(Bad, message)
        Ok(status) -> #(Keep, Message(..message, status: Some(status)))
      }
    }
    <<":authority":utf8>>, Request(..) -> {
      use <- bool.guard(!all(value, authority_byte), #(Bad, message))
      use message <- once(message, name, value)
      #(Keep, message)
    }
    <<":method":utf8>>, Request(ours:, ..) -> {
      use <- bool.guard(!all(value, token_byte), #(Bad, message))
      use message <- once(message, name, value)
      case method(value) {
        // a promised request can't be one to connect
        Connect if !ours -> #(Bad, message)
        method -> #(Keep, Message(..message, method:))
      }
    }
    <<":path":utf8>>, Request(..) -> {
      let fine = fn(byte) { byte > 32 && byte != 127 }
      use <- bool.guard(!all(value, fine), #(Bad, message))
      use message <- once(message, name, value)
      let path = case value {
        <<"/", _:bytes>> -> Absolute
        <<"*">> -> Asterisk
        _ -> OtherPath
      }
      #(Keep, Message(..message, path:))
    }
    <<":scheme":utf8>>, Request(..) -> {
      use <- bool.guard(!is_scheme(value), #(Bad, message))
      use message <- once(message, name, value)
      let web = same(value, "http") || same(value, "https")
      #(Keep, Message(..message, web:))
    }
    <<":protocol":utf8>>, Request(protocols: True, ..) -> {
      use message <- once(message, name, value)
      let blank = all(value, fn(byte) { byte == 32 || byte == 9 })
      case check_value(value, lax_spaces) && !blank {
        True -> #(Keep, message)
        False -> #(Bad, message)
      }
    }
    _, _ -> #(Bad, message)
  }
}

fn read_plain(
  message: Message,
  name: BitArray,
  value: BitArray,
  kind: Kind,
  trailer: Bool,
  lax_spaces: Bool,
) -> #(Verdict, Message) {
  case name, kind {
    <<"connection":utf8>>, _
    | <<"keep-alive":utf8>>, _
    | <<"proxy-connection":utf8>>, _
    | <<"transfer-encoding":utf8>>, _
    | <<"upgrade":utf8>>, _
    -> #(Bad, message)
    <<"te":utf8>>, _ ->
      case same(value, "trailers") {
        True -> #(Keep, message)
        False -> #(Bad, message)
      }
    <<"host":utf8>>, Request(..) -> {
      use <- bool.guard(!all(value, authority_byte), #(Leave, message))
      use message <- once(message, name, value)
      #(Keep, message)
    }
    <<"content-length":utf8>>, Request(..) -> read_length(message, value)
    <<"content-length":utf8>>, Response -> {
      let status = option.unwrap(message.status, -1)
      case status, message.length {
        204, None if value == <<"0":utf8>> -> #(
          Leave,
          Message(..message, length: Some(0)),
        )
        204, _ -> #(Bad, message)
        _, _ if status >= 100 && status < 200 -> #(Bad, message)
        _, _ if status >= 200 && status < 300 && message.method == Connect -> #(
          Leave,
          message,
        )
        _, _ -> read_length(message, value)
      }
    }
    <<"priority":utf8>>, Request(ours:, ..) ->
      case check_value(value, lax_spaces) {
        False -> #(Leave, Message(..message, priority: Some(BadPriority)))
        True if trailer || !ours || message.priority == Some(BadPriority) -> #(
          Keep,
          message,
        )
        True -> #(
          Keep,
          Message(
            ..message,
            priority: Some(read_priority(value, message.priority)),
          ),
        )
      }
    _, _ ->
      case check_value(value, lax_spaces) {
        True -> #(Keep, message)
        False -> #(Leave, message)
      }
  }
}

fn read_length(message: Message, value: BitArray) -> #(Verdict, Message) {
  case message.length, digits(value) {
    None, Ok(length) -> #(Keep, Message(..message, length: Some(length)))
    _, _ -> #(Bad, message)
  }
}

/// `u=3, i`. Anything else in it is skipped.
fn read_priority(value: BitArray, before: Option(Priority)) -> Priority {
  let start = case before {
    Some(Priority(..) as priority) -> priority
    _ -> Priority(urgency: 3, incremental: False)
  }
  bit_array.to_string(value)
  |> result.try(fn(text) {
    string.split(text, ",")
    |> list.try_fold(start, fn(priority, member) {
      let assert [member, ..] = string.split(member, ";")
      case string.trim(member), priority {
        "u=" <> urgency, Priority(incremental:, ..) -> {
          use urgency <- result.try(int.parse(urgency))
          case urgency >= 0 && urgency <= 7 {
            True -> Ok(Priority(urgency:, incremental:))
            False -> Error(Nil)
          }
        }
        "i", Priority(..) | "i=?1", Priority(..) ->
          Ok(Priority(..priority, incremental: True))
        "i=?0", Priority(..) -> Ok(Priority(..priority, incremental: False))
        "u", _ | "i=" <> _, _ -> Error(Nil)
        _, _ -> Ok(priority)
      }
    })
  })
  |> result.unwrap(BadPriority)
}

// ---- a whole set of headers, and the body ----

pub fn end_of_request(
  message: Message,
  promised: Bool,
) -> Result(Message, Nil) {
  let has = list.contains(message.seen, _)
  let authority = has(<<":authority":utf8>>)
  let protocol = has(<<":protocol":utf8>>)
  let path = has(<<":path":utf8>>)
  let scheme = has(<<":scheme":utf8>>)
  let connect = message.method == Connect
  use message <- result.map(case connect && !protocol {
    True ->
      case authority && !path && !scheme {
        True -> Ok(Message(..message, length: None))
        False -> Error(Nil)
      }
    False -> {
      let whole =
        has(<<":method":utf8>>)
        && path
        && scheme
        && { authority || has(<<"host":utf8>>) }
      let path_fits =
        !message.web
        || message.path == Absolute
        || { message.method == Options && message.path == Asterisk }
      case whole && path_fits && { !protocol || { connect && authority } } {
        True -> Ok(message)
        False -> Error(Nil)
      }
    }
  })
  case promised {
    True -> Message(..new(), method: message.method)
    False -> message
  }
}

pub fn end_of_response(message: Message) -> Result(Message, Nil) {
  use status <- result.map(option.to_result(message.status, Nil))
  case status {
    _ if status < 200 ->
      Message(..new(), method: message.method, more_to_come: True)
    _ -> {
      let length = case message.method {
        _ if status == 304 || status == 204 -> Some(0)
        Head -> Some(0)
        Connect -> None
        _ -> message.length
      }
      Message(..message, length:, more_to_come: False)
    }
  }
}

/// whether the message can end here
pub fn can_end(message: Message) -> Bool {
  !message.more_to_come
  && option.unwrap(message.length, message.received) == message.received
}

/// counts bytes of the body
pub fn body(message: Message, size: Int) -> Result(Message, Nil) {
  let received = message.received + size
  let too_long = received > option.unwrap(message.length, received)
  case message.more_to_come || too_long {
    True -> Error(Nil)
    False -> Ok(Message(..message, received:))
  }
}

// ---- bytes ----

fn all(bytes: BitArray, fine: fn(Int) -> Bool) -> Bool {
  case bytes {
    <<byte, rest:bytes>> ->
      case fine(byte) {
        True -> all(rest, fine)
        False -> False
      }
    _ -> True
  }
}

fn same(value: BitArray, text: String) -> Bool {
  result.map(bit_array.to_string(value), string.lowercase) == Ok(text)
}

/// An upper-case letter is an error, and any other wrong byte makes the header
/// one to leave out.
fn check_name(name: BitArray) -> Verdict {
  case name {
    <<byte, rest:bytes>> ->
      case byte >= 65 && byte <= 90, token_byte(byte) {
        True, _ -> Bad
        False, True -> check_name(rest)
        False, False -> Leave
      }
    _ -> Keep
  }
}

fn check_value(value: BitArray, lax_spaces: Bool) -> Bool {
  let last = bit_array.byte_size(value) - 1
  let spaced = case value {
    <<first, _:bytes>> if first == 32 || first == 9 -> True
    <<_:bytes-size(last), last>> if last == 32 || last == 9 -> True
    _ -> False
  }
  { lax_spaces || !spaced }
  && all(value, fn(byte) { byte >= 32 && byte != 127 || byte == 9 })
}

fn is_letter(byte: Int) -> Bool {
  byte >= 97 && byte <= 122 || byte >= 65 && byte <= 90
}

fn is_digit(byte: Int) -> Bool {
  byte >= 48 && byte <= 57
}

/// letters, digits and !#$%&'*+-.^_`|~
fn token_byte(byte: Int) -> Bool {
  case byte {
    33
    | 35
    | 36
    | 37
    | 38
    | 39
    | 42
    | 43
    | 45
    | 46
    | 94
    | 95
    | 96
    | 124
    | 126 -> True
    _ -> is_letter(byte) || is_digit(byte)
  }
}

/// letters, digits and !$%&'()*+,-.:;=[]_~
fn authority_byte(byte: Int) -> Bool {
  case byte {
    33 | 36 | 37 | 38 | 39 | 40 | 41 | 42 | 43 | 44 | 45 | 46 -> True
    58 | 59 | 61 | 91 | 93 | 95 | 126 -> True
    _ -> is_letter(byte) || is_digit(byte)
  }
}

fn is_scheme(value: BitArray) -> Bool {
  case value {
    <<first, rest:bytes>> ->
      is_letter(first)
      && all(rest, fn(byte) {
        is_letter(byte)
        || is_digit(byte)
        || byte == 43
        || byte == 45
        || byte == 46
      })
    _ -> False
  }
}

fn status(value: BitArray) -> Result(Int, Nil) {
  case value {
    <<first, _, _>> if first != 48 -> digits(value)
    _ -> Error(Nil)
  }
}

fn digits(value: BitArray) -> Result(Int, Nil) {
  case value != <<>> && all(value, is_digit) {
    True ->
      bit_array.to_string(value)
      |> result.try(int.parse)
      |> result.try(fn(number) {
        case number <= 0x7FFFFFFFFFFFFFFF {
          True -> Ok(number)
          False -> Error(Nil)
        }
      })
    False -> Error(Nil)
  }
}
