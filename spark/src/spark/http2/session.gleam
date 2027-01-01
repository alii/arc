//// One side of a connection of HTTP/2 (RFC 9113): the frames that come in and
//// go out, the streams and how much each may send. It only turns bytes into
//// events and back; whoever holds the session moves the bytes.
////
//// It follows nghttp2, which Node uses, down to the order of the checks and
//// the words it says goodbye with.

import gleam/bit_array
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/order
import gleam/result
import spark/http2/hpack.{type Header}
import spark/http2/message.{type Message}

// ---- what a session is ----

pub type Options {
  Options(
    server: Bool,
    /// the largest table our headers are packed with
    table_size: Int,
    /// how many promised streams can wait for their response
    max_reserved: Int,
    /// the most bytes a set of headers we send can take, before packing
    max_header_block: Int,
    /// how many streams we can open before the other side's settings came
    peer_max_streams: Int,
    /// a header's value can start and end with a space
    lax_spaces: Bool,
    padding: Padding,
    /// how many settings a frame can hold
    max_settings: Int,
    /// how many streams the other side can reset at once, and per second
    resets: #(Int, Int),
  )
}

pub type Padding {
  NoPadding
  /// up to a multiple of 8 bytes
  Aligned
  MaxPadding
}

pub opaque type Session {
  Session(
    options: Options,
    // what comes in
    input: BitArray,
    reading: Reading,
    /// what is left to do for a frame whose event was given out
    received: List(Step),
    decoder: hpack.Decoder,
    /// whether the headers that begin are wanted
    answer: Answer,
    // what goes out
    greeted: Bool,
    urgent: Queue(Frame),
    regular: Queue(Frame),
    requests: Queue(Frame),
    ready: Ready,
    turn: Int,
    sent: List(Step),
    encoder: hpack.Encoder,
    output: List(BitArray),
    written: List(Int),
    // the streams
    streams: Dict(Int, Stream),
    bodies: Dict(Int, Body),
    opened: Int,
    next_id: Int,
    last_received: Int,
    last_processed: Int,
    last_sent: Int,
    incoming: Int,
    outgoing: Int,
    reserved: Int,
    // settings
    local: Settings,
    remote: Settings,
    remote_known: Bool,
    unconfirmed: List(List(#(Int, Int))),
    next_max_streams: Int,
    next_push: Bool,
    next_protocols: Bool,
    // how much can come in and go out
    window: Window,
    send_window: Int,
    // the end
    goaway: Goaway,
    local_last: Int,
    remote_last: Int,
    // what the other side may do only so often
    replies: Int,
    resets: Allowance,
    oddities: Allowance,
    now: Int,
  )
}

type Reading {
  Greeting(left: BitArray)
  FirstFrame
  NextFrame
  /// the headers go on in the next frame
  InHeaders(block: Block, frames: Int)
  InData(stream: Int, flags: Int, size: Int, left: Int, padding: Int)
  /// data nobody wants, which still counts
  InLostData(left: Int)
  /// after an error nothing more is read
  Deaf
}

type Block {
  Block(stream: Int, kind: BlockKind, flags: Int, text: BitArray, wanted: Bool)
}

type BlockKind {
  /// as nghttp2 numbers them
  HeadersOf(category: Int)
  PromiseOf(stream: Int)
}

pub type Answer {
  /// takes at most so many headers, of so many bytes together
  Accept(headers: Int, bytes: Int)
  Refuse
}

type Step {
  TakeBlock(Block)
  EndHeaders(stream: Int, flags: Int, category: Int)
  EndRead(stream: Int)
  Close(stream: Int, code: Int)
  CloseAbove(last: Int, ours: Bool)
  CountReset
  Terminate(code: Int, reason: String)
  Attach(stream: Int, body: Bool)
}

type Stream {
  Stream(
    id: Int,
    phase: Phase,
    /// streams that are as urgent take turns in the order they were opened
    order: Int,
    /// the other side is done, and we are
    read: Bool,
    wrote: Bool,
    /// promised, and the response hasn't come yet
    promised: Bool,
    message: Message,
    window: Window,
    send_window: Int,
    urgency: Int,
    incremental: Bool,
    last_size: Int,
    data: Option(Data),
    queued: Option(Turn),
  )
}

type Phase {
  Initial
  Opening
  Opened
  Closing
  Reserved
}

/// a stream's body goes out, unless it waits for more of it or for room
type Data {
  Data(waiting: Bool, blocked: Bool)
}

/// what a stream has to send
type Body {
  Body(writes: Queue(#(BitArray, Int)), size: Int, ended: Bool, trailers: Bool)
}

type Window {
  Window(
    size: Int,
    /// bytes that came in and weren't given back
    received: Int,
    /// those of them that were read
    consumed: Int,
    reduced: Int,
    /// an update is on its way
    queued: Bool,
  )
}

pub type Settings {
  Settings(
    table_size: Int,
    push: Int,
    max_streams: Int,
    window: Int,
    frame_size: Int,
    max_headers: Int,
    protocols: Int,
    priorities: Int,
  )
}

type Goaway {
  Goaway(
    submitted: Bool,
    /// the last frame we send is a goaway, and then it is over
    last: Bool,
    last_sent: Bool,
    sent: Bool,
    received: Bool,
  )
}

type Frame {
  /// `canceled` is set when the stream was reset before its request went out
  RequestFrame(
    stream: Int,
    headers: List(Header),
    body: Bool,
    canceled: Option(Int),
  )
  HeadersFrame(stream: Int, headers: List(Header), ends: Bool, body: Bool)
  PromiseFrame(stream: Int, promised: Int, headers: List(Header))
  ResetFrame(stream: Int, code: Int, anyway: Bool)
  SettingsFrame(List(#(Int, Int)))
  SettingsAck
  PingFrame(ack: Bool, data: BitArray)
  GoawayFrame(last_stream: Int, code: Int, data: BitArray, last: Bool)
  WindowFrame(stream: Int, more: Int)
  AltsvcFrame(stream: Int, origin: BitArray, value: BitArray)
  OriginFrame(List(BitArray))
}

/// What came in. After each event but the last two, `next` goes on.
pub type Event {
  /// headers begin: `answer` whether they are wanted before going on
  Began(stream: Int, category: Int)
  Headers(stream: Int, category: Int, flags: Int, headers: List(Header))
  Chunk(stream: Int, data: BitArray)
  DataFrame(stream: Int, flags: Int, size: Int)
  Reset(stream: Int)
  SettingsCame(ack: Bool, settings: List(#(Int, Int)))
  Ping(ack: Bool, data: BitArray)
  GoawayCame(code: Int, last_stream: Int, data: BitArray)
  Altsvc(stream: Int, origin: BitArray, value: BitArray)
  Origins(List(BitArray))
  Closed(stream: Int, code: Int)
  Invalid(error: Int)
  /// the first frame wasn't settings, so this may not be HTTP/2
  NoSettings
  Starved
  Failed(error: Int)
}

/// What happens as frames go out. After each event but the last, `send` goes
/// on.
pub type Sending {
  NotSent(stream: Int, kind: Int, error: Int)
  /// the body is out, and the trailers can follow
  Trailers(stream: Int)
  /// the stream has nothing to send, and isn't at its end
  Wants(stream: Int)
  Ended(stream: Int, code: Int)
  GoawaySent
  /// the bytes, piece by piece as nghttp2 gives them, and the writes that are
  /// in them to the end
  Bytes(pieces: List(BitArray), written: List(Int))
}

// nghttp2's numbers for what goes wrong

const invalid_argument = -501

const protocol = -505

const no_more_ids = -509

const stream_closed = -510

const stream_closing = -511

const stream_ended = -512

const invalid_stream_state = -514

const not_allowed = -516

const invalid_state = -519

const frame_size = -522

const flow_control = -524

const push_disabled = -528

const session_closing = -530

const bad_header = -531

const bad_message = -532

const refused = -533

const bad_greeting = -903

const flooded = -904

const too_many_continuations = -905

// the codes HTTP/2 itself has

const no_error = 0

const protocol_error = 1

const internal_error = 2

const flow_control_error = 3

const stream_closed_error = 5

const frame_size_error = 6

const refused_stream = 7

const cancel = 8

const compression_error = 9

const enhance_your_calm = 11

const end_stream = 1

const end_headers = 4

const padded = 8

const has_priority = 32

const max_window = 0x7FFFFFFF

const max_frame = 16_384

const max_replies = 1000

const max_continuations = 8

const no_limit = 0xFFFFFFFF

const greeting = <<"PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n":utf8>>

pub fn new(options: Options) -> Session {
  let Options(server:, table_size:, peer_max_streams:, resets:, ..) = options
  let settings =
    Settings(
      table_size: 4096,
      push: 1,
      max_streams: no_limit,
      window: 65_535,
      frame_size: max_frame,
      max_headers: no_limit,
      protocols: 0,
      priorities: no_limit,
    )
  Session(
    options:,
    input: <<>>,
    reading: case server {
      True -> Greeting(greeting)
      False -> FirstFrame
    },
    received: [],
    decoder: hpack.decoder(),
    answer: Refuse,
    greeted: server,
    urgent: empty_queue(),
    regular: empty_queue(),
    requests: empty_queue(),
    ready: none_ready(),
    turn: 0,
    sent: [],
    encoder: hpack.encoder(table_size),
    output: [],
    written: [],
    streams: dict.new(),
    bodies: dict.new(),
    opened: 0,
    next_id: case server {
      True -> 2
      False -> 1
    },
    last_received: 0,
    last_processed: 0,
    last_sent: 0,
    incoming: 0,
    outgoing: 0,
    reserved: 0,
    local: settings,
    remote: Settings(..settings, max_streams: peer_max_streams),
    remote_known: False,
    unconfirmed: [],
    next_max_streams: no_limit,
    next_push: True,
    next_protocols: False,
    window: new_window(65_535),
    send_window: 65_535,
    goaway: Goaway(
      submitted: False,
      last: False,
      last_sent: False,
      sent: False,
      received: False,
    ),
    local_last: max_window,
    remote_last: max_window,
    replies: 0,
    resets: allowance(resets.0, resets.1),
    oddities: allowance(10_000, 330),
    now: 0,
  )
}

fn new_window(size: Int) -> Window {
  Window(size:, received: 0, consumed: 0, reduced: 0, queued: False)
}

// ---- small things ----

type Queue(item) {
  Queue(front: List(item), back: List(item))
}

fn empty_queue() -> Queue(item) {
  Queue(front: [], back: [])
}

fn push(queue: Queue(item), item: item) -> Queue(item) {
  Queue(..queue, back: [item, ..queue.back])
}

fn pop(queue: Queue(item)) -> Result(#(item, Queue(item)), Nil) {
  case queue {
    Queue(front: [item, ..front], ..) -> Ok(#(item, Queue(..queue, front:)))
    Queue(front: [], back: []) -> Error(Nil)
    Queue(front: [], back:) -> pop(Queue(front: list.reverse(back), back: []))
  }
}

fn is_empty(queue: Queue(item)) -> Bool {
  queue.front == [] && queue.back == []
}

fn queue_size(queue: Queue(item)) -> Int {
  list.length(queue.front) + list.length(queue.back)
}

/// so many at once, and then so many every second
type Allowance {
  Allowance(burst: Int, rate: Int, left: Int, at: Int)
}

fn allowance(burst: Int, rate: Int) -> Allowance {
  Allowance(burst:, rate:, left: burst, at: 0)
}

fn spend(allowance: Allowance, now: Int) -> Result(Allowance, Nil) {
  let Allowance(burst:, rate:, left:, at:) = allowance
  let left = int.min(burst, left + rate * int.max(0, now - at))
  case left {
    0 -> Error(Nil)
    _ -> Ok(Allowance(..allowance, left: left - 1, at: now))
  }
}

/// The streams that have something to send, by whose turn it is.
type Ready

/// how urgent it is, how much it sent, which was opened first and its id
type Turn =
  #(Int, Int, Int, Int)

@external(erlang, "gb_sets", "new")
fn none_ready() -> Ready

@external(erlang, "gb_sets", "add_element")
fn add_ready(turn: Turn, ready: Ready) -> Ready

@external(erlang, "gb_sets", "del_element")
fn remove_ready(turn: Turn, ready: Ready) -> Ready

@external(erlang, "gb_sets", "is_empty")
fn nobody_ready(ready: Ready) -> Bool

@external(erlang, "gb_sets", "smallest")
fn first_ready(ready: Ready) -> Turn

// ---- the streams ----

fn is_ours(session: Session, id: Int) -> Bool {
  id != 0 && { id % 2 == 0 } == session.options.server
}

/// whether nobody has used the stream yet
fn is_idle(session: Session, id: Int) -> Bool {
  case is_ours(session, id) {
    True -> session.last_sent < id
    False -> session.last_received < id && id != 0
  }
}

fn get(session: Session, id: Int) -> Result(Stream, Nil) {
  dict.get(session.streams, id)
}

fn put(session: Session, stream: Stream) -> Session {
  Session(..session, streams: dict.insert(session.streams, stream.id, stream))
}

fn open(session: Session, id: Int, phase: Phase) -> Session {
  let ours = is_ours(session, id)
  let reserved = phase == Reserved
  let stream =
    Stream(
      id:,
      phase:,
      order: session.opened,
      read: reserved && ours,
      wrote: reserved && !ours,
      promised: reserved,
      message: message.new(),
      window: new_window(session.local.window),
      send_window: session.remote.window,
      urgency: 3,
      incremental: False,
      last_size: 0,
      data: None,
      queued: None,
    )
  let session = put(Session(..session, opened: session.opened + 1), stream)
  case reserved, ours {
    True, True -> session
    True, False -> Session(..session, reserved: session.reserved + 1)
    False, True -> Session(..session, outgoing: session.outgoing + 1)
    False, False -> Session(..session, incoming: session.incoming + 1)
  }
}

/// Takes the stream away. The holder of the session has to be told.
fn remove(session: Session, stream: Stream) -> Session {
  let session = unqueue(session, stream)
  let session =
    Session(..session, streams: dict.delete(session.streams, stream.id))
  case stream.promised, is_ours(session, stream.id) {
    True, True -> session
    True, False -> Session(..session, reserved: session.reserved - 1)
    False, True -> Session(..session, outgoing: session.outgoing - 1)
    False, False -> Session(..session, incoming: session.incoming - 1)
  }
}

/// a stream with data gets its turn
fn queue(session: Session, stream: Stream) -> Session {
  let Stream(id:, urgency:, order:, ..) = stream
  let sent = case stream.incremental {
    True -> session.turn + stream.last_size
    False -> session.turn
  }
  let turn = #(urgency, sent, order, id)
  let session = unqueue(session, stream)
  Session(..session, ready: add_ready(turn, session.ready))
  |> put(Stream(..stream, queued: Some(turn)))
}

fn unqueue(session: Session, stream: Stream) -> Session {
  case stream.queued {
    Some(turn) ->
      Session(..session, ready: remove_ready(turn, session.ready))
      |> put(Stream(..stream, queued: None))
    None -> put(session, stream)
  }
}

/// the stream has nothing more to send
fn detach(session: Session, stream: Stream) -> Session {
  unqueue(session, Stream(..stream, data: None))
}

fn hold(session: Session, stream: Stream, data: Data) -> Session {
  unqueue(session, Stream(..stream, data: Some(data)))
}

fn resume(session: Session, stream: Stream, data: Data) -> Session {
  let stream = Stream(..stream, data: Some(data))
  case data.waiting || data.blocked {
    True -> put(session, stream)
    False -> queue(session, stream)
  }
}

pub fn wants_read(session: Session) -> Bool {
  let Goaway(last_sent:, sent:, received:, ..) = session.goaway
  !last_sent && { dict.size(session.streams) > 0 || !{ sent || received } }
}

pub fn wants_write(session: Session) -> Bool {
  !session.goaway.last_sent
  && {
    !is_empty(session.urgent)
    || !is_empty(session.regular)
    || { session.send_window > 0 && !nobody_ready(session.ready) }
    || { !is_empty(session.requests) && can_open(session) }
  }
}

fn can_open(session: Session) -> Bool {
  session.outgoing < session.remote.max_streams
}

fn is_closing(session: Session) -> Bool {
  session.goaway.last || { !wants_read(session) && !wants_write(session) }
}

// ---- frames that wait to go out ----

fn soon(session: Session, frame: Frame) -> Session {
  Session(..session, urgent: push(session.urgent, frame))
}

fn later(session: Session, frame: Frame) -> Session {
  Session(..session, regular: push(session.regular, frame))
}

fn reset(session: Session, id: Int, code: Int, anyway: Bool) -> Session {
  let stream = get(session, id)
  let known = case stream, is_ours(session, id) {
    Ok(Stream(phase: Closing, ..)), _ -> False
    _, True -> id < session.next_id
    _, False -> id <= session.last_received
  }
  use <- bool.guard(!known, session)
  case cancel_request(session, id, code), stream {
    Ok(session), _ -> session
    Error(Nil), Ok(stream) ->
      put(session, Stream(..stream, phase: Closing))
      |> later(ResetFrame(stream: id, code:, anyway:))
    Error(Nil), Error(Nil) ->
      case anyway {
        True -> later(session, ResetFrame(stream: id, code:, anyway:))
        False -> session
      }
  }
}

/// a request that hasn't gone out doesn't have to
fn cancel_request(
  session: Session,
  id: Int,
  code: Int,
) -> Result(Session, Nil) {
  let Queue(front:, back:) = session.requests
  let front = list.append(front, list.reverse(back))
  let #(before, rest) =
    list.split_while(front, fn(frame) {
      case frame {
        RequestFrame(stream:, ..) -> stream < id
        _ -> True
      }
    })
  case rest {
    [RequestFrame(stream:, canceled: None, ..) as frame, ..rest]
      if stream == id
    -> {
      let frame = RequestFrame(..frame, canceled: Some(code))
      let front = list.append(before, [frame, ..rest])
      Ok(Session(..session, requests: Queue(front:, back: [])))
    }
    _ -> Error(Nil)
  }
}

fn add_goaway(
  session: Session,
  last_stream: Int,
  code: Int,
  data: BitArray,
  last: Bool,
) -> Result(Session, Int) {
  let long = bit_array.byte_size(data) + 8 > max_frame
  case is_ours(session, last_stream) || long {
    True -> Error(invalid_argument)
    False -> {
      let last_stream = int.min(last_stream, session.local_last)
      let goaway =
        Goaway(
          ..session.goaway,
          submitted: True,
          last: last || session.goaway.last,
        )
      Session(..session, goaway:)
      |> later(GoawayFrame(last_stream:, code:, data:, last:))
      |> Ok
    }
  }
}

/// says goodbye, and why
fn terminate(session: Session, code: Int, reason: String) -> Session {
  use <- bool.guard(session.goaway.last, session)
  let session = Session(..session, reading: Deaf, input: <<>>)
  add_goaway(session, session.last_processed, code, <<reason:utf8>>, True)
  |> result.unwrap(session)
}

// ---- how much can come in ----

/// whether it is time to tell the other side that it can send more
fn is_due(size: Int, received: Int) -> Bool {
  received > 0 && received >= size / 2
}

fn consumed(window: Window, size: Int) -> Result(#(Window, Option(Int)), Nil) {
  let consumed = window.consumed + size
  let window = Window(..window, consumed:)
  let more = int.min(consumed, window.received)
  case consumed > max_window, !window.queued && is_due(window.size, more) {
    True, _ -> Error(Nil)
    False, False -> Ok(#(window, None))
    False, True -> {
      let window =
        Window(
          ..window,
          received: window.received - more,
          consumed: consumed - more,
          queued: True,
        )
      Ok(#(window, Some(more)))
    }
  }
}

fn consume_connection(session: Session, size: Int) -> Session {
  case consumed(session.window, size) {
    Error(Nil) -> terminate(session, flow_control_error, "")
    Ok(#(window, None)) -> Session(..session, window:)
    Ok(#(window, Some(more))) ->
      later(Session(..session, window:), WindowFrame(stream: 0, more:))
  }
}

/// the holder read so much of a stream's data
pub fn consume(session: Session, id: Int, size: Int) -> Session {
  case get(session, id) {
    Error(Nil) -> session
    Ok(stream) ->
      case consumed(stream.window, size) {
        Error(Nil) -> terminate(session, flow_control_error, "")
        Ok(#(window, None)) -> put(session, Stream(..stream, window:))
        Ok(#(window, Some(more))) ->
          put(session, Stream(..stream, window:))
          |> later(WindowFrame(stream: id, more:))
      }
  }
}

/// bytes of data came in, wanted or not
fn arrived(window: Window, size: Int) -> Result(Window, Nil) {
  let received = window.received + size
  case received > window.size || received > max_window {
    True -> Error(Nil)
    False -> Ok(Window(..window, received:))
  }
}

fn connection_arrived(session: Session, size: Int) -> Session {
  case arrived(session.window, size) {
    Ok(window) -> Session(..session, window:)
    Error(Nil) -> terminate(session, flow_control_error, "")
  }
}

fn stream_arrived(session: Session, stream: Stream, size: Int) -> Session {
  case arrived(stream.window, size) {
    Ok(window) -> put(session, Stream(..stream, window:))
    Error(Nil) -> terminate(session, flow_control_error, "")
  }
}

/// how much can come in on the whole connection before it is read
pub fn set_window(session: Session, size: Int) -> Result(Session, Int) {
  let window = session.window
  let more = size - window.size
  case int.compare(more, 0) {
    _ if size < 0 -> Error(invalid_argument)
    order.Eq -> Ok(session)
    order.Lt -> {
      let window =
        Window(
          ..window,
          size:,
          received: window.received + more,
          reduced: window.reduced - more,
        )
      Ok(Session(..session, window:))
    }
    order.Gt -> {
      let back = int.min(window.reduced, more)
      let window =
        Window(
          ..window,
          size:,
          received: window.received + back,
          reduced: window.reduced - back,
        )
      let session = Session(..session, window:)
      case more - back {
        0 -> Ok(connection_arrived(session, 0))
        more -> {
          let window = Window(..window, queued: True)
          Session(..session, window:)
          |> later(WindowFrame(stream: 0, more:))
          |> Ok
        }
      }
    }
  }
}

// ---- what comes in ----

/// takes bytes from the other side, and the time in seconds
pub fn receive(session: Session, bytes: BitArray, now: Int) -> Session {
  case wants_read(session) {
    True ->
      Session(..session, now:, input: case session.input {
        <<>> -> bytes
        input -> <<input:bits, bytes:bits>>
      })
    False -> Session(..session, now:, input: <<>>)
  }
}

pub fn answer(session: Session, answer: Answer) -> Session {
  Session(..session, answer:)
}

/// the next thing in what came in
pub fn next(session: Session) -> #(Event, Session) {
  case session.received {
    [step, ..received] -> act(Session(..session, received:), step)
    [] -> read(session)
  }
}

fn then(session: Session, steps: List(Step)) -> Session {
  Session(..session, received: list.append(steps, session.received))
}

fn act(session: Session, step: Step) -> #(Event, Session) {
  case step {
    TakeBlock(block) ->
      take_block(session, Block(..block, wanted: session.answer != Refuse), 0)
    EndHeaders(stream:, flags:, category:) ->
      next(end_headers_of(session, stream, flags, category))
    EndRead(stream:) -> next(end_read(session, stream))
    Close(stream:, code:) ->
      case get(session, stream) {
        Ok(stream) -> #(Closed(stream.id, code), remove(session, stream))
        Error(Nil) -> next(session)
      }
    CloseAbove(last:, ours:) -> next(then(session, above(session, last, ours)))
    CountReset -> next(count_reset(session))
    Terminate(code:, reason:) -> next(terminate(session, code, reason))
    Attach(..) -> next(session)
  }
}

fn above(session: Session, last: Int, ours: Bool) -> List(Step) {
  dict.keys(session.streams)
  |> list.filter(fn(id) { id > last && is_ours(session, id) == ours })
  |> list.sort(int.compare)
  |> list.map(Close(_, refused_stream))
}

fn count_reset(session: Session) -> Session {
  use <- bool.guard(
    !session.options.server || session.goaway.submitted,
    session,
  )
  case spend(session.resets, session.now) {
    Ok(resets) -> Session(..session, resets:)
    Error(Nil) ->
      add_goaway(session, session.last_received, internal_error, <<>>, False)
      |> result.unwrap(session)
  }
}

/// something odd that is fine once in a while
fn count_oddity(session: Session) -> Session {
  use <- bool.guard(session.goaway.last, session)
  case spend(session.oddities, session.now) {
    Ok(oddities) -> Session(..session, oddities:)
    Error(Nil) -> terminate(session, enhance_your_calm, "")
  }
}

fn end_headers_of(
  session: Session,
  id: Int,
  flags: Int,
  category: Int,
) -> Session {
  case get(session, id) {
    Error(Nil) -> session
    Ok(stream) -> {
      let wanted = case category == 0 {
        True -> message.priority(stream.message)
        False -> None
      }
      let session = case wanted {
        Some(message.Priority(urgency:, incremental:)) ->
          set_priority(session, stream, urgency, incremental)
        _ -> session
      }
      case has(flags, end_stream) {
        True -> end_read(session, id)
        False -> session
      }
    }
  }
}

fn set_priority(
  session: Session,
  stream: Stream,
  urgency: Int,
  incremental: Bool,
) -> Session {
  let changed = Stream(..stream, urgency:, incremental:)
  case stream.queued {
    Some(_) -> queue(session, changed)
    None -> put(session, changed)
  }
}

/// the other side is done with a stream
fn end_read(session: Session, id: Int) -> Session {
  case get(session, id) {
    Error(Nil) -> session
    Ok(stream) -> {
      let session = put(session, Stream(..stream, read: True))
      case stream.wrote {
        True -> then(session, [Close(id, no_error)])
        False -> session
      }
    }
  }
}

/// an error that ends the connection
fn broken(
  session: Session,
  error: Int,
  code: Int,
  reason: String,
) -> #(Event, Session) {
  #(Invalid(error), then(session, [Terminate(code:, reason:)]))
}

fn read(session: Session) -> #(Event, Session) {
  let input = session.input
  case session.reading {
    Deaf -> #(Starved, Session(..session, input: <<>>))
    Greeting(left:) -> read_greeting(session, left)
    FirstFrame ->
      case input {
        <<_:24, 4, flags, _:bytes>> if flags % 2 == 0 ->
          read(Session(..session, reading: NextFrame))
        <<_:72, _:bytes>> -> {
          let bye = Terminate(protocol_error, "SETTINGS expected")
          #(NoSettings, then(session, [bye]))
        }
        _ -> #(Starved, session)
      }
    NextFrame ->
      case input {
        <<size:24, kind, flags, _:1, stream:31, rest:bytes>> ->
          read_frame(session, size, kind, flags, stream, rest)
        _ -> #(Starved, session)
      }
    InHeaders(block:, frames:) ->
      case input {
        <<size:24, kind, flags, _:1, stream:31, rest:bytes>> ->
          read_continuation(
            session,
            block,
            frames,
            size,
            kind == 9 && stream == block.stream,
            flags,
            rest,
          )
        _ -> #(Starved, session)
      }
    InData(stream:, flags:, size:, left:, padding:) ->
      case input {
        <<>> if left > 0 -> #(Starved, session)
        _ -> read_data(session, stream, flags, size, left, padding)
      }
    InLostData(left: 0) -> read(Session(..session, reading: NextFrame))
    InLostData(left:) ->
      case input {
        <<>> -> #(Starved, session)
        _ -> {
          let #(data, rest) = split(input, left)
          let size = bit_array.byte_size(data)
          let reading = InLostData(left - size)
          Session(..session, reading:, input: rest)
          |> connection_arrived(size)
          |> consume_connection(size)
          |> next
        }
      }
  }
}

fn split(bytes: BitArray, at: Int) -> #(BitArray, BitArray) {
  case bytes {
    <<start:bytes-size(at), rest:bytes>> -> #(start, rest)
    _ -> #(bytes, <<>>)
  }
}

fn read_greeting(session: Session, left: BitArray) -> #(Event, Session) {
  let #(came, rest) = split(session.input, bit_array.byte_size(left))
  let size = bit_array.byte_size(came)
  case left {
    <<expected:bytes-size(size), left:bytes>> if expected == came -> {
      let session = Session(..session, input: rest)
      case left {
        <<>> -> read(Session(..session, reading: FirstFrame))
        _ -> #(Starved, Session(..session, reading: Greeting(left)))
      }
    }
    _ -> #(Failed(bad_greeting), session)
  }
}

fn bit(set: Bool) -> Int {
  case set {
    True -> 1
    False -> 0
  }
}

fn has(flags: Int, flag: Int) -> Bool {
  int.bitwise_and(flags, flag) != 0
}

/// Goes on once all of a frame is there.
fn whole(
  session: Session,
  size: Int,
  rest: BitArray,
  read: fn(Session, BitArray) -> #(Event, Session),
) -> #(Event, Session) {
  case rest {
    <<payload:bytes-size(size), rest:bytes>> ->
      read(Session(..session, input: rest), payload)
    _ -> #(Starved, session)
  }
}

fn read_frame(
  session: Session,
  size: Int,
  kind: Int,
  flags: Int,
  id: Int,
  rest: BitArray,
) -> #(Event, Session) {
  let wrong_size = fn() { next(terminate(session, frame_size_error, "")) }
  let server = session.options.server
  let odd = fn() {
    use session, _payload <- whole(session, size, rest)
    next(count_oddity(session))
  }
  case kind {
    _ if size > session.local.frame_size ->
      next(terminate(session, frame_size_error, "too large frame size"))
    0 -> begin_data(session, size, flags, id, rest)
    1 -> {
      let priority = case has(flags, has_priority) {
        True -> 5
        False -> 0
      }
      use <- bool.lazy_guard(!has(flags, padded) && size < priority, wrong_size)
      use session, payload <- whole(session, size, rest)
      let words = "HEADERS"
      use session, text <- unpad(session, flags, payload, priority, words)
      case text {
        <<_:1, parent:31, _, text:bytes>> if priority == 5 ->
          begin_headers(session, id, flags, text, Some(parent))
        _ -> begin_headers(session, id, flags, text, None)
      }
    }
    2 if size != 5 -> wrong_size()
    // whose turn it is isn't decided this way any more
    2 -> odd()
    3 | 8 if size != 4 -> wrong_size()
    3 -> {
      use session, payload <- whole(session, size, rest)
      let assert <<code:32>> = payload
      read_reset(session, id, code)
    }
    4 -> {
      let ack = has(flags, 1)
      let entries = size / 6
      use <- bool.lazy_guard(size % 6 != 0 || ack && size > 0, wrong_size)
      case !ack && session.replies >= max_replies {
        True -> #(Failed(flooded), session)
        False if entries > session.options.max_settings ->
          next(terminate(
            session,
            enhance_your_calm,
            "SETTINGS: too many setting entries",
          ))
        False -> {
          use session, payload <- whole(session, size, rest)
          read_settings(session, id, ack, entries_of(payload))
        }
      }
    }
    5 -> {
      use <- bool.lazy_guard(!has(flags, padded) && size < 4, wrong_size)
      use session, payload <- whole(session, size, rest)
      let words = "PUSH_PROMISE"
      use session, text <- unpad(session, flags, payload, 4, words)
      let assert <<_:1, promised:31, text:bytes>> = text
      let kind = PromiseOf(promised)
      begin_promise(
        session,
        Block(stream: id, kind:, flags:, text:, wanted: True),
        promised,
      )
    }
    6 if size != 8 -> wrong_size()
    6 -> {
      use session, data <- whole(session, size, rest)
      read_ping(session, id, has(flags, 1), data)
    }
    7 if size < 8 -> wrong_size()
    7 -> {
      use session, payload <- whole(session, size, rest)
      let assert <<_:1, last:31, code:32, data:bytes>> = payload
      read_goaway(session, id, last, code, data)
    }
    8 -> {
      use session, payload <- whole(session, size, rest)
      let assert <<_:1, more:31>> = payload
      read_window(session, id, more)
    }
    9 -> next(terminate(session, protocol_error, "CONTINUATION: unexpected"))
    10 if !server && size < 2 -> wrong_size()
    10 if !server -> {
      use session, payload <- whole(session, size, rest)
      case payload {
        <<length:16, origin:bytes-size(length), value:bytes>> ->
          read_altsvc(session, id, origin, value)
        _ -> next(terminate(session, frame_size_error, ""))
      }
    }
    12 if !server && id == 0 && flags < 16 -> {
      use session, payload <- whole(session, size, rest)
      case read_origins(payload, []) {
        Ok(origins) -> #(Origins(origins), session)
        Error(Nil) -> next(session)
      }
    }
    _ -> odd()
  }
}

/// takes the padding off a frame of headers that holds at least so much
fn unpad(
  session: Session,
  flags: Int,
  payload: BitArray,
  least: Int,
  words: String,
  next_step: fn(Session, BitArray) -> #(Event, Session),
) -> #(Event, Session) {
  let wrong = fn(why) { next(terminate(session, protocol_error, words <> why)) }
  use <- bool.lazy_guard(!has(flags, padded), fn() {
    next_step(session, payload)
  })
  case payload {
    <<>> -> wrong(": insufficient padding space")
    <<padding, rest:bytes>> -> {
      let size = bit_array.byte_size(rest) - padding
      case rest {
        <<text:bytes-size(size), _:bytes>> if size >= least ->
          next_step(session, text)
        _ -> wrong(": invalid padding")
      }
    }
    _ -> wrong(": invalid padding")
  }
}

// ---- headers ----

fn begin_headers(
  session: Session,
  id: Int,
  flags: Int,
  text: BitArray,
  parent: Option(Int),
) -> #(Event, Session) {
  let block = fn(category) {
    Block(stream: id, kind: HeadersOf(category), flags:, text:, wanted: True)
  }
  let begin = fn(session, category) {
    #(Began(id, category), then(session, [TakeBlock(block(category))]))
  }
  let skip = fn(session, category) {
    take_block(session, Block(..block(category), wanted: False), 0)
  }
  case get(session, id) {
    Error(Nil) ->
      begin_request(session, id, parent == Some(id), begin(_, 0), skip(_, 0))
    Ok(Stream(phase: Reserved, ..) as stream) -> {
      let limit = session.local.max_streams
      let goaway = session.goaway
      case Nil {
        _ if session.options.server ->
          broken(
            session,
            protocol,
            protocol_error,
            "HEADERS: no HEADERS allowed from client in reserved state",
          )
        _ if limit <= session.incoming ->
          broken(
            session,
            protocol,
            protocol_error,
            "push response HEADERS: max concurrent streams exceeded",
          )
        _ if goaway.last || goaway.sent -> skip(session, 2)
        _ if session.next_max_streams <= session.incoming -> {
          let session = reset(session, id, refused_stream, True)
          let block = Block(..block(2), wanted: False)
          #(
            Invalid(refused),
            then(Session(..session, answer: Refuse), [TakeBlock(block)]),
          )
        }
        _ -> {
          let stream = Stream(..stream, phase: Opened, promised: False)
          let reserved = session.reserved - 1
          let incoming = session.incoming + 1
          put(Session(..session, reserved:, incoming:), stream)
          |> begin(2)
        }
      }
    }
    Ok(Stream(read: True, ..)) ->
      broken(
        session,
        stream_closed,
        stream_closed_error,
        "HEADERS: stream closed",
      )
    Ok(Stream(phase:, ..) as stream) ->
      case phase, is_ours(session, id) {
        Opening, True -> begin(put(session, Stream(..stream, phase: Opened)), 1)
        Opened, _ -> begin(session, 3)
        Closing, _ | _, True -> skip(session, 3)
        _, False -> begin(session, 3)
      }
  }
}

fn begin_request(
  session: Session,
  id: Int,
  own_parent: Bool,
  begin: fn(Session) -> #(Event, Session),
  skip: fn(Session) -> #(Event, Session),
) -> #(Event, Session) {
  let wrong = fn(session, why) {
    broken(session, protocol, protocol_error, "request HEADERS: " <> why)
  }
  let goaway = session.goaway
  let new = is_idle(session, id) && !is_ours(session, id)
  case session.options.server, new {
    _, _ if id == 0 -> wrong(session, "stream_id == 0")
    False, _ ->
      case is_idle(session, id) {
        True -> wrong(session, "client received request")
        False -> skip(session)
      }
    True, False ->
      case is_ours(session, id) {
        True -> wrong(session, "invalid stream_id")
        False -> skip(session)
      }
    True, True -> {
      let session = Session(..session, last_received: id)
      case session.incoming {
        incoming if incoming >= session.local.max_streams ->
          wrong(session, "max concurrent streams exceeded")
        _ if goaway.last || goaway.sent -> skip(session)
        _ if own_parent -> wrong(session, "depend on itself")
        incoming if incoming >= session.next_max_streams -> {
          let #(event, session) = skip(reset(session, id, refused_stream, True))
          // the headers have to be read even so, and nothing comes of them
          case event {
            Starved -> #(Invalid(refused), session)
            _ -> #(event, session)
          }
        }
        _ ->
          Session(..open(session, id, Opening), last_processed: id)
          |> begin
      }
    }
  }
}

fn begin_promise(
  session: Session,
  block: Block,
  promised: Int,
) -> #(Event, Session) {
  let id = block.stream
  let wrong = fn(why) {
    broken(session, protocol, protocol_error, "PUSH_PROMISE: " <> why)
  }
  let goaway = session.goaway
  let skip = fn(session) {
    take_block(session, Block(..block, wanted: False), 0)
  }
  let usable = !is_ours(session, promised) && is_idle(session, promised)
  case get(session, id) {
    _ if id == 0 -> wrong("stream_id == 0")
    _ if session.options.server || session.local.push == 0 ->
      wrong("push disabled")
    stream ->
      case stream {
        _ if id % 2 == 0 -> wrong("invalid stream_id")
        _ if goaway.last || goaway.sent -> skip(session)
        _ if !usable -> wrong("invalid promised_stream_id")
        _ if session.last_sent < id -> wrong("stream in idle")
        Ok(Stream(phase:, read:, ..))
          if phase != Closing
          && session.next_push
          && session.reserved < session.options.max_reserved
        ->
          case read {
            True ->
              broken(
                Session(..session, last_received: promised),
                stream_closed,
                stream_closed_error,
                "PUSH_PROMISE: stream closed",
              )
            False -> {
              let session =
                Session(
                  ..open(session, promised, Reserved),
                  last_received: promised,
                  last_processed: promised,
                )
              #(Began(promised, 0), then(session, [TakeBlock(block)]))
            }
          }
        _ ->
          Session(..session, last_received: promised)
          |> reset(promised, cancel, True)
          |> skip
      }
  }
}

/// A set of headers can go on over more frames, and nothing else can come in
/// between.
fn take_block(
  session: Session,
  block: Block,
  frames: Int,
) -> #(Event, Session) {
  case has(block.flags, end_headers) {
    True -> end_block(Session(..session, reading: NextFrame), block)
    False -> {
      let reading = InHeaders(block:, frames:)
      next(Session(..session, reading:))
    }
  }
}

fn read_continuation(
  session: Session,
  block: Block,
  frames: Int,
  size: Int,
  expected: Bool,
  flags: Int,
  rest: BitArray,
) -> #(Event, Session) {
  case expected {
    False ->
      next(terminate(
        session,
        protocol_error,
        "unexpected non-CONTINUATION frame or stream_id is invalid",
      ))
    True if frames >= max_continuations -> #(
      Failed(too_many_continuations),
      session,
    )
    True if size > session.local.frame_size ->
      next(terminate(session, frame_size_error, "too large frame size"))
    True -> {
      use session, more <- whole(session, size, rest)
      let flags =
        int.bitwise_or(block.flags, int.bitwise_and(flags, end_headers))
      let text = <<block.text:bits, more:bits>>
      take_block(session, Block(..block, flags:, text:), frames + 1)
    }
  }
}

fn subject(block: Block) -> Int {
  case block.kind {
    HeadersOf(_) -> block.stream
    PromiseOf(stream:) -> stream
  }
}

fn end_block(session: Session, block: Block) -> #(Event, Session) {
  let stream = get(session, subject(block))
  case hpack.decode(session.decoder, block.text), stream {
    Error(Nil), Ok(Stream(phase:, id:, ..))
      if phase != Closing && block.wanted
    ->
      reset(session, id, compression_error, True)
      |> terminate(compression_error, "")
      |> next
    Error(Nil), _ -> next(terminate(session, compression_error, ""))
    Ok(#(headers, decoder)), Ok(stream) if block.wanted ->
      check_headers(Session(..session, decoder:), block, stream, headers)
    Ok(#(_, decoder)), _ -> next(Session(..session, decoder:))
  }
}

fn check_headers(
  session: Session,
  block: Block,
  stream: Stream,
  headers: List(Header),
) -> #(Event, Session) {
  let server = session.options.server
  let trailer =
    block.kind == HeadersOf(3)
    && { server || !message.expects_more(stream.message) }
  let kind = case server, block.kind {
    True, _ -> message.Request(protocols: session.next_protocols, ours: True)
    False, PromiseOf(_) -> message.Request(protocols: False, ours: False)
    False, HeadersOf(_) -> message.Response
  }
  let #(headers_left, bytes_left) = case session.answer {
    Accept(headers:, bytes:) -> #(headers, bytes)
    Refuse -> #(0, 0)
  }
  let lax = session.options.lax_spaces
  let read = fn(message, header) {
    message.read(message, header, kind, trailer, lax)
  }
  let #(verdict, message, kept) =
    keep_headers(stream.message, headers, read, headers_left, bytes_left, [])
  let session = put(session, Stream(..stream, message:))
  case verdict {
    Ok(Nil) -> end_message(session, block, kept)
    Error(0) -> next(reset(session, stream.id, enhance_your_calm, False))
    Error(error) -> bad_stream(session, stream.id, error)
  }
}

/// The headers the holder gets, or the error that stops them. 0 is for more
/// than it wants.
fn keep_headers(
  message: Message,
  headers: List(Header),
  read: fn(Message, Header) -> #(message.Verdict, Message),
  headers_left: Int,
  bytes_left: Int,
  kept: List(Header),
) -> #(Result(Nil, Int), Message, List(Header)) {
  case headers {
    [] -> #(Ok(Nil), message, list.reverse(kept))
    [header, ..rest] ->
      case read(message, header) {
        #(message.Bad, message) -> #(Error(bad_header), message, [])
        #(message.Leave, message) ->
          keep_headers(message, rest, read, headers_left, bytes_left, kept)
        #(message.Keep, message) -> {
          let size =
            32
            + bit_array.byte_size(header.name)
            + bit_array.byte_size(header.value)
          let bytes_left = bytes_left - size
          case headers_left == 0 || bytes_left < 0 {
            True -> #(Error(0), message, [])
            False ->
              keep_headers(message, rest, read, headers_left - 1, bytes_left, [
                header,
                ..kept
              ])
          }
        }
      }
  }
}

/// a stream's message breaks a rule, which ends the stream
fn bad_stream(session: Session, id: Int, error: Int) -> #(Event, Session) {
  let session = count_oddity(reset(session, id, protocol_error, True))
  #(Invalid(error), session)
}

fn end_message(
  session: Session,
  block: Block,
  headers: List(Header),
) -> #(Event, Session) {
  let Block(stream: id, kind:, flags:, ..) = block
  let about = subject(block)
  let ends = has(flags, end_stream) && kind != PromiseOf(about)
  case get(session, id), get(session, about) {
    Error(Nil), _ | Ok(Stream(phase: Closing, ..)), _ | _, Error(Nil) ->
      next(session)
    Ok(_), Ok(stream) -> {
      let checked = case kind {
        PromiseOf(_) -> message.end_of_request(stream.message, True)
        HeadersOf(0) -> message.end_of_request(stream.message, False)
        HeadersOf(1) | HeadersOf(2) -> message.end_of_response(stream.message)
        HeadersOf(_) ->
          case message.expects_more(stream.message), ends {
            True, _ -> message.end_of_response(stream.message)
            False, True -> Ok(stream.message)
            False, False -> Error(Nil)
          }
      }
      case checked {
        Ok(message) if !ends -> came(session, stream, message, block, headers)
        Ok(message) ->
          case message.can_end(message) {
            True -> came(session, stream, message, block, headers)
            False -> bad_end(session, stream, ends)
          }
        Error(Nil) -> bad_end(session, stream, ends)
      }
    }
  }
}

fn bad_end(session: Session, stream: Stream, ends: Bool) -> #(Event, Session) {
  put(session, Stream(..stream, read: stream.read || ends))
  |> bad_stream(stream.id, bad_message)
}

fn came(
  session: Session,
  stream: Stream,
  message: Message,
  block: Block,
  headers: List(Header),
) -> #(Event, Session) {
  let Block(kind:, flags:, ..) = block
  let session = put(session, Stream(..stream, message:))
  // priority and padding say nothing to who gets the headers
  case kind {
    PromiseOf(stream:) -> #(Headers(stream, 0, flags, headers), session)
    HeadersOf(category) -> #(
      Headers(stream.id, category, flags, headers),
      then(session, [EndHeaders(stream: stream.id, flags:, category:)]),
    )
  }
}

// ---- data ----

fn begin_data(
  session: Session,
  size: Int,
  flags: Int,
  id: Int,
  rest: BitArray,
) -> #(Event, Session) {
  let wrong = fn(code, why) { next(terminate(session, code, "DATA: " <> why)) }
  let lost = fn() {
    next(Session(..session, reading: InLostData(size), input: rest))
  }
  case get(session, id) {
    _ if id == 0 -> wrong(protocol_error, "stream_id == 0")
    Error(Nil) ->
      case is_idle(session, id) {
        True -> wrong(protocol_error, "stream in idle")
        False -> lost()
      }
    Ok(Stream(read: True, ..)) ->
      wrong(stream_closed_error, "stream in half-closed(remote)")
    Ok(Stream(phase: Closing, ..)) -> lost()
    Ok(Stream(phase: Reserved, ..)) ->
      wrong(protocol_error, "stream in reserved")
    Ok(Stream(phase:, ..) as stream) ->
      case phase == Opened || !is_ours(session, id), has(flags, padded), rest {
        False, _, _ -> wrong(protocol_error, "stream not opened")
        True, False, _ ->
          Session(
            ..session,
            reading: InData(stream: id, flags:, size:, left: size, padding: 0),
            input: rest,
          )
          |> empty_data(size, flags)
          |> next
        True, True, _ if size == 0 ->
          wrong(protocol_error, "insufficient padding space")
        True, True, <<padding, rest:bytes>> -> {
          let left = size - 1
          let reading = InData(stream: id, flags:, size:, left:, padding:)
          let session = Session(..session, reading:, input: rest)
          let session =
            connection_arrived(session, 1)
            |> stream_arrived(stream, 1)
            |> consume_connection(1)
            |> consume(id, 1)
          case padding > left {
            True ->
              next(terminate(session, protocol_error, "DATA: invalid padding"))
            False -> next(empty_data(session, left, flags))
          }
        }
        True, True, _ -> #(Starved, session)
      }
  }
}

fn empty_data(session: Session, left: Int, flags: Int) -> Session {
  case left == 0 && !has(flags, end_stream) {
    True -> count_oddity(session)
    False -> session
  }
}

fn read_data(
  session: Session,
  id: Int,
  flags: Int,
  size: Int,
  left: Int,
  padding: Int,
) -> #(Event, Session) {
  case get(session, id), left {
    Error(Nil), _ -> next(Session(..session, reading: InLostData(left)))
    Ok(stream), 0 -> end_data(session, stream, flags, size)
    Ok(stream), _ -> {
      let #(part, rest) = split(session.input, left)
      let came = bit_array.byte_size(part)
      let left = left - came
      let reading = InData(stream: id, flags:, size:, left:, padding:)
      let session =
        Session(..session, reading:, input: rest)
        |> connection_arrived(came)
        |> stream_arrived(stream, came)
      let data_size = int.max(0, came - int.max(0, padding - left))
      let session = case came - data_size {
        0 -> session
        pad -> consume(consume_connection(session, pad), id, pad)
      }
      case session.reading, data_size {
        Deaf, _ | _, 0 -> next(session)
        _, _ -> give_data(session, id, left, split(part, data_size).0)
      }
    }
  }
}

fn give_data(
  session: Session,
  id: Int,
  left: Int,
  data: BitArray,
) -> #(Event, Session) {
  let size = bit_array.byte_size(data)
  let session = consume_connection(session, size)
  case get(session, id) {
    Error(Nil) -> next(session)
    Ok(stream) ->
      case message.body(stream.message, size) {
        Ok(message) -> #(
          Chunk(id, data),
          put(session, Stream(..stream, message:)),
        )
        Error(Nil) ->
          Session(..session, reading: InLostData(left))
          |> bad_stream(id, protocol)
      }
  }
}

fn end_data(
  session: Session,
  stream: Stream,
  flags: Int,
  size: Int,
) -> #(Event, Session) {
  let session = Session(..session, reading: NextFrame)
  let ends = has(flags, end_stream)
  let event = DataFrame(stream.id, flags, size)
  case stream.phase {
    Closing -> next(session)
    _ if !ends -> #(event, session)
    _ ->
      case message.can_end(stream.message) {
        True -> #(event, then(session, [EndRead(stream.id)]))
        False -> bad_end(session, stream, True)
      }
  }
}

// ---- the other frames ----

fn read_reset(session: Session, id: Int, code: Int) -> #(Event, Session) {
  let wrong = fn(why) {
    broken(session, protocol, protocol_error, "RST_STREAM: " <> why)
  }
  case id == 0, is_idle(session, id) {
    True, _ -> wrong("stream_id == 0")
    False, True -> wrong("stream in idle")
    False, False -> {
      let session = case get(session, id) {
        Ok(stream) -> put(session, Stream(..stream, read: True))
        Error(Nil) -> session
      }
      #(Reset(id), then(session, [Close(id, code), CountReset]))
    }
  }
}

fn entries_of(payload: BitArray) -> List(#(Int, Int)) {
  case payload {
    <<id:16, value:32, rest:bytes>> -> [#(id, value), ..entries_of(rest)]
    _ -> []
  }
}

fn read_settings(
  session: Session,
  id: Int,
  ack: Bool,
  entries: List(#(Int, Int)),
) -> #(Event, Session) {
  case ack, session.unconfirmed {
    _, _ if id != 0 ->
      broken(session, protocol, protocol_error, "SETTINGS: stream_id != 0")
    True, [] ->
      broken(session, protocol, protocol_error, "SETTINGS: unexpected ACK")
    True, [ours, ..unconfirmed] ->
      case confirm(Session(..session, unconfirmed:), ours) {
        Ok(session) -> #(SettingsCame(True, []), session)
        Error(Nil) -> broken(session, flow_control, flow_control_error, "")
      }
    False, _ -> {
      let session = case session.remote_known {
        True -> session
        False -> {
          let remote = Settings(..session.remote, max_streams: no_limit)
          Session(..session, remote:, remote_known: True)
        }
      }
      case list.try_fold(latest(entries), session, take_setting) {
        Error(#(error, code, why)) -> broken(session, error, code, why)
        Ok(session) -> {
          let session = case session.remote.priorities == no_limit {
            True -> {
              let remote = Settings(..session.remote, priorities: 0)
              Session(..session, remote:)
            }
            False -> session
          }
          let session = case is_closing(session) {
            True -> session
            False ->
              soon(
                Session(..session, replies: session.replies + 1),
                SettingsAck,
              )
          }
          #(SettingsCame(False, entries), session)
        }
      }
    }
  }
}

/// Of a setting that came twice only the last counts, where the first was. The
/// size of the table is the exception, since the smallest one empties it.
fn latest(entries: List(#(Int, Int))) -> List(#(Int, Int)) {
  use kept, #(id, value) <- list.fold(entries, [])
  case id {
    2 | 3 | 4 | 5 | 6 | 8 | 9 -> list.key_set(kept, id, value)
    _ -> list.append(kept, [#(id, value)])
  }
}

/// a setting of the other side
fn take_setting(
  session: Session,
  entry: #(Int, Int),
) -> Result(Session, #(Int, Int, String)) {
  let #(id, value) = entry
  let remote = session.remote
  let wrong = fn(why) {
    Error(#(protocol, protocol_error, "SETTINGS: " <> why))
  }
  let with = fn(remote) { Ok(Session(..session, remote:)) }
  let yes_or_no = value < 2
  let server = session.options.server
  case id {
    1 -> {
      let encoder = hpack.resize(session.encoder, value)
      let remote = Settings(..remote, table_size: value)
      Ok(Session(..session, encoder:, remote:))
    }
    2 if !yes_or_no -> wrong("invalid SETTINGS_ENBLE_PUSH")
    2 if !server && value == 1 -> wrong("server attempted to enable push")
    2 -> with(Settings(..remote, push: value))
    3 -> with(Settings(..remote, max_streams: value))
    4 if value > max_window ->
      Error(#(
        flow_control,
        flow_control_error,
        "SETTINGS: too large SETTINGS_INITIAL_WINDOW_SIZE",
      ))
    4 -> {
      use session <- result.map(
        dict.values(session.streams)
        |> list.try_fold(session, fn(session, stream) {
          widen(session, stream, value - remote.window)
        })
        |> result.replace_error(#(flow_control, flow_control_error, "")),
      )
      Session(..session, remote: Settings(..remote, window: value))
    }
    5 if value < max_frame || value > 16_777_215 ->
      wrong("invalid SETTINGS_MAX_FRAME_SIZE")
    5 -> with(Settings(..remote, frame_size: value))
    6 -> with(Settings(..remote, max_headers: value))
    8 if !yes_or_no -> wrong("invalid SETTINGS_ENABLE_CONNECT_PROTOCOL")
    8 if !server && remote.protocols == 1 && value == 0 ->
      wrong("server attempted to disable SETTINGS_ENABLE_CONNECT_PROTOCOL")
    8 -> with(Settings(..remote, protocols: value))
    9 if !yes_or_no -> wrong("invalid SETTINGS_NO_RFC7540_PRIORITIES")
    9 if remote.priorities != no_limit && remote.priorities != value ->
      wrong("SETTINGS_NO_RFC7540_PRIORITIES cannot be changed")
    9 -> with(Settings(..remote, priorities: value))
    _ -> Ok(session)
  }
}

/// more or less can go out on a stream
fn widen(session: Session, stream: Stream, more: Int) -> Result(Session, Nil) {
  let send_window = stream.send_window + more
  let stream = Stream(..stream, send_window:)
  case send_window > max_window, stream.data {
    True, _ -> Error(Nil)
    False, Some(Data(blocked: True, waiting:)) if send_window > 0 ->
      Ok(resume(session, stream, Data(blocked: False, waiting:)))
    False, _ -> Ok(put(session, stream))
  }
}

/// the other side knows our settings now
fn confirm(
  session: Session,
  entries: List(#(Int, Int)),
) -> Result(Session, Nil) {
  use session, #(id, value) <- list.try_fold(entries, session)
  let local = session.local
  let with = fn(local) { Ok(Session(..session, local:)) }
  case id {
    1 -> {
      let decoder = hpack.allow(session.decoder, value)
      let local = Settings(..local, table_size: value)
      Ok(Session(..session, decoder:, local:))
    }
    2 -> with(Settings(..local, push: value))
    3 -> with(Settings(..local, max_streams: value))
    4 -> {
      use session <- result.map(
        dict.values(session.streams)
        |> list.try_fold(session, fn(session, stream) {
          let size = stream.window.size + value - local.window
          let window = Window(..stream.window, size:)
          case size > max_window {
            True -> Error(Nil)
            False ->
              put(session, Stream(..stream, window:))
              |> consume(stream.id, 0)
              |> Ok
          }
        }),
      )
      Session(..session, local: Settings(..local, window: value))
    }
    5 -> with(Settings(..local, frame_size: value))
    6 -> with(Settings(..local, max_headers: value))
    8 -> with(Settings(..local, protocols: value))
    9 -> with(Settings(..local, priorities: value))
    _ -> Ok(session)
  }
}

fn read_ping(
  session: Session,
  id: Int,
  ack: Bool,
  data: BitArray,
) -> #(Event, Session) {
  case id != 0, ack || is_closing(session) {
    True, _ -> broken(session, protocol, protocol_error, "PING: stream_id != 0")
    False, True -> #(Ping(ack, data), session)
    False, False ->
      case session.replies >= max_replies {
        True -> #(Failed(flooded), session)
        False -> #(
          Ping(ack, data),
          soon(
            Session(..session, replies: session.replies + 1),
            PingFrame(ack: True, data:),
          ),
        )
      }
  }
}

fn read_goaway(
  session: Session,
  id: Int,
  last: Int,
  code: Int,
  data: BitArray,
) -> #(Event, Session) {
  let wrong = fn(why) {
    broken(session, protocol, protocol_error, "GOAWAY: " <> why)
  }
  let odd_last = last > 0 && !is_ours(session, last)
  case id != 0, odd_last || session.remote_last < last {
    True, _ -> wrong("stream_id != 0")
    False, True -> wrong("invalid last_stream_id")
    False, False -> {
      let goaway = Goaway(..session.goaway, received: True)
      let session = Session(..session, goaway:, remote_last: last)
      #(
        GoawayCame(code, last, data),
        then(session, [CloseAbove(last:, ours: True)]),
      )
    }
  }
}

fn read_window(session: Session, id: Int, more: Int) -> #(Event, Session) {
  let wrong = fn(why) { broken(session, protocol, protocol_error, why) }
  let zero = "WINDOW_UPDATE: window_size_increment == 0"
  case get(session, id) {
    _ if id == 0 && more == 0 -> wrong(zero)
    _ if id == 0 -> {
      let send_window = session.send_window + more
      case send_window > max_window {
        True -> broken(session, flow_control, flow_control_error, "")
        False -> next(Session(..session, send_window:))
      }
    }
    Error(Nil) ->
      case is_idle(session, id) {
        True -> wrong("WINDOW_UPDATE to idle stream")
        False -> next(session)
      }
    Ok(Stream(phase: Reserved, ..)) if id % 2 == 0 && !session.options.server ->
      wrong("WINDOW_UPADATE to reserved stream")
    Ok(_) if more == 0 -> wrong(zero)
    Ok(stream) ->
      case widen(session, stream, more) {
        Ok(session) -> next(session)
        Error(Nil) ->
          broken(
            session,
            flow_control,
            flow_control_error,
            "WINDOW_UPDATE: window size overflow",
          )
      }
  }
}

fn read_altsvc(
  session: Session,
  id: Int,
  origin: BitArray,
  value: BitArray,
) -> #(Event, Session) {
  case { id == 0 } == { origin == <<>> }, get(session, id) {
    True, _ -> #(Invalid(protocol), session)
    False, Error(Nil) if id != 0 -> next(session)
    False, Ok(Stream(phase: Closing, ..)) -> next(session)
    False, _ if value == <<>> -> #(Invalid(protocol), session)
    False, _ -> #(Altsvc(id, origin, value), session)
  }
}

fn read_origins(
  payload: BitArray,
  origins: List(BitArray),
) -> Result(List(BitArray), Nil) {
  case payload {
    <<>> -> Ok(list.reverse(origins))
    <<0:16, rest:bytes>> -> read_origins(rest, origins)
    <<size:16, origin:bytes-size(size), rest:bytes>> ->
      read_origins(rest, [origin, ..origins])
    _ -> Error(Nil)
  }
}

// ---- what the holder wants to send ----

/// A request, with the id of its stream. It goes out once there is room for
/// one more stream.
pub fn request(
  session: Session,
  headers: List(Header),
  body: Bool,
  trailers: Bool,
) -> Result(#(Int, Session), Int) {
  let id = session.next_id
  use <- bool.guard(session.options.server, Error(protocol))
  use <- bool.guard(id > max_window, Error(no_more_ids))
  let frame = RequestFrame(stream: id, headers:, body:, canceled: None)
  let requests = push(session.requests, frame)
  let session =
    Session(..session, requests:, next_id: id + 2)
    |> start_body(id, !body, trailers)
  Ok(#(id, session))
}

/// what the holder has to send on a stream is kept until it forgets the stream
fn start_body(
  session: Session,
  id: Int,
  ended: Bool,
  trailers: Bool,
) -> Session {
  let body = Body(writes: empty_queue(), size: 0, ended:, trailers:)
  Session(..session, bodies: dict.insert(session.bodies, id, body))
}

/// the holder takes a stream that the other side began
pub fn hold_stream(session: Session, id: Int) -> Session {
  start_body(session, id, False, False)
}

pub fn forget_stream(session: Session, id: Int) -> Session {
  Session(..session, bodies: dict.delete(session.bodies, id))
}

pub fn respond(
  session: Session,
  id: Int,
  headers: List(Header),
  body: Bool,
  trailers: Bool,
) -> Result(Session, Int) {
  use <- bool.guard(id <= 0, Error(invalid_argument))
  use <- bool.guard(!session.options.server, Error(protocol))
  let #(body, session) = case dict.get(session.bodies, id) {
    Ok(held) -> {
      let held = Body(..held, trailers: held.trailers || trailers)
      let bodies = dict.insert(session.bodies, id, held)
      #(body && !held.ended, Session(..session, bodies:))
    }
    Error(Nil) -> #(False, session)
  }
  Ok(send_headers(
    session,
    HeadersFrame(stream: id, headers:, ends: !body, body:),
  ))
}

/// Headers that aren't a request go out first when they answer a promise.
fn send_headers(session: Session, frame: Frame) -> Session {
  case frame {
    HeadersFrame(stream:, ..) ->
      case get(session, stream) {
        Ok(Stream(phase: Reserved, ..)) ->
          Session(..session, requests: push(session.requests, frame))
        _ -> later(session, frame)
      }
    _ -> later(session, frame)
  }
}

/// headers before the response
pub fn inform(
  session: Session,
  id: Int,
  headers: List(Header),
) -> Result(Session, Int) {
  use <- bool.guard(id <= 0, Error(invalid_argument))
  Ok(send_headers(
    session,
    HeadersFrame(stream: id, headers:, ends: False, body: False),
  ))
}

/// Headers after the body. Without any, an empty frame of data ends the
/// stream.
pub fn trail(
  session: Session,
  id: Int,
  headers: List(Header),
) -> Result(Session, Int) {
  use <- bool.guard(id <= 0, Error(invalid_argument))
  case headers, get(session, id) {
    [], Error(Nil) -> Error(stream_closed)
    [], Ok(Stream(data: Some(_), ..)) -> Error(-529)
    [], Ok(stream) -> Ok(attach(session, stream))
    _, _ ->
      Ok(send_headers(
        session,
        HeadersFrame(stream: id, headers:, ends: True, body: False),
      ))
  }
}

fn attach(session: Session, stream: Stream) -> Session {
  let data = Data(waiting: False, blocked: False)
  queue(session, Stream(..stream, data: Some(data)))
}

/// promises the response to a request the other side didn't make
pub fn promise(
  session: Session,
  id: Int,
  headers: List(Header),
  body: Bool,
) -> Result(#(Int, Session), Int) {
  let promised = session.next_id
  use <- bool.guard(id <= 0 || is_ours(session, id), Error(invalid_argument))
  use <- bool.guard(!session.options.server, Error(protocol))
  use <- bool.guard(promised > max_window, Error(no_more_ids))
  use _ <- result.map(get(session, id) |> result.replace_error(stream_closed))
  let session =
    Session(..session, next_id: promised + 2)
    |> open(promised, Reserved)
    |> start_body(promised, !body, False)
    |> later(PromiseFrame(stream: id, promised:, headers:))
  #(promised, session)
}

pub fn reset_stream(session: Session, id: Int, code: Int) -> Session {
  reset(session, id, code, False)
}

pub fn say_goodbye(
  session: Session,
  code: Int,
  last_stream: Int,
  data: BitArray,
) -> Result(Session, Int) {
  use <- bool.guard(session.goaway.last, Ok(session))
  let last_stream = case last_stream <= 0 {
    True -> session.last_processed
    False -> last_stream
  }
  add_goaway(session, last_stream, code, data, False)
}

/// says goodbye for good, whatever is still open
pub fn finish(session: Session, code: Int) -> Session {
  terminate(session, code, "")
}

pub fn settings_fit(entries: List(#(Int, Int))) -> Bool {
  use #(id, value) <- list.all(entries)
  case id {
    2 | 8 | 9 -> value < 2
    4 -> value <= max_window
    5 -> value >= max_frame && value <= 16_777_215
    _ -> True
  }
}

pub fn change_settings(
  session: Session,
  entries: List(#(Int, Int)),
) -> Result(Session, Int) {
  use <- bool.guard(!settings_fit(entries), Error(invalid_argument))
  let last = fn(id, otherwise) {
    list.key_find(list.reverse(entries), id) |> result.unwrap(otherwise)
  }
  let flag = fn(id, otherwise) { last(id, bit(otherwise)) == 1 }
  Session(
    ..session,
    unconfirmed: list.append(session.unconfirmed, [entries]),
    next_max_streams: last(3, session.next_max_streams),
    next_push: flag(2, session.next_push),
    next_protocols: flag(8, session.next_protocols),
  )
  |> soon(SettingsFrame(entries))
  |> Ok
}

pub fn ping(session: Session, data: BitArray) -> Session {
  soon(session, PingFrame(ack: False, data:))
}

pub fn altsvc(
  session: Session,
  id: Int,
  origin: BitArray,
  value: BitArray,
) -> Result(Session, Int) {
  let size = bit_array.byte_size(origin) + bit_array.byte_size(value)
  let fits = { id == 0 } != { origin == <<>> } && size + 2 <= max_frame
  case session.options.server, fits {
    False, _ -> Error(invalid_state)
    True, False -> Error(invalid_argument)
    True, True -> Ok(later(session, AltsvcFrame(stream: id, origin:, value:)))
  }
}

pub fn origins(
  session: Session,
  origins: List(BitArray),
) -> Result(Session, Int) {
  let size =
    list.fold(origins, 0, fn(size, origin) {
      size + 2 + bit_array.byte_size(origin)
    })
  case session.options.server, size <= max_frame {
    False, _ -> Error(invalid_state)
    True, False -> Error(invalid_argument)
    True, True -> Ok(later(session, OriginFrame(origins)))
  }
}

/// More of a stream's body. The number comes back once all of it is out.
pub fn write(
  session: Session,
  id: Int,
  data: BitArray,
  number: Int,
) -> Session {
  case dict.get(session.bodies, id) {
    Error(Nil) -> session
    Ok(body) -> {
      let writes = push(body.writes, #(data, number))
      let size = body.size + bit_array.byte_size(data)
      go_on(session, id, Body(..body, writes:, size:))
    }
  }
}

/// a stream's body ends here
pub fn end_body(session: Session, id: Int) -> Session {
  case dict.get(session.bodies, id) {
    Error(Nil) -> session
    Ok(body) -> go_on(session, id, Body(..body, ended: True))
  }
}

fn go_on(session: Session, id: Int, body: Body) -> Session {
  let session =
    Session(..session, bodies: dict.insert(session.bodies, id, body))
  case get(session, id) {
    Ok(Stream(data: Some(Data(waiting: True, blocked:)), ..) as stream) ->
      resume(session, stream, Data(waiting: False, blocked:))
    _ -> session
  }
}

/// how much of a stream's body hasn't gone out
pub fn unsent(session: Session, id: Int) -> Int {
  case dict.get(session.bodies, id) {
    Ok(body) -> body.size
    Error(Nil) -> 0
  }
}

pub fn set_next_id(session: Session, id: Int) -> Result(Session, Nil) {
  let ours = is_ours(session, id)
  case id > 0 && id <= max_window && id >= session.next_id && ours {
    True -> Ok(Session(..session, next_id: id))
    False -> Error(Nil)
  }
}

// ---- what goes out ----

/// the next thing that happens as frames go out
pub fn send(session: Session) -> #(Sending, Session) {
  case session.sent, session.greeted {
    _, False -> send(Session(..session, greeted: True, output: [greeting]))
    [step, ..sent], True -> settle(Session(..session, sent:), step)
    [], True ->
      case pop_frame(session) {
        Ok(#(frame, session)) -> send_frame(session, frame)
        Error(Nil) ->
          case session.send_window > 0 && !nobody_ready(session.ready) {
            True -> send_data(session)
            False -> #(
              Bytes(list.reverse(session.output), list.reverse(session.written)),
              Session(..session, output: [], written: []),
            )
          }
      }
  }
}

fn pop_frame(session: Session) -> Result(#(Frame, Session), Nil) {
  use <- result.lazy_or({
    use #(frame, urgent) <- result.map(pop(session.urgent))
    #(frame, Session(..session, urgent:))
  })
  use <- result.lazy_or({
    use #(frame, regular) <- result.map(pop(session.regular))
    #(frame, Session(..session, regular:))
  })
  use <- bool.guard(!can_open(session), Error(Nil))
  use #(frame, requests) <- result.map(pop(session.requests))
  #(frame, Session(..session, requests:))
}

/// what follows from a frame that went out
fn settle(session: Session, step: Step) -> #(Sending, Session) {
  case step {
    Close(stream:, code:) ->
      case get(session, stream) {
        Ok(stream) -> #(Ended(stream.id, code), remove(session, stream))
        Error(Nil) -> send(session)
      }
    CloseAbove(last:, ours:) -> {
      let steps = above(session, last, ours)
      send(Session(..session, sent: list.append(steps, session.sent)))
    }
    Attach(stream:, body: True) ->
      case get(session, stream) {
        Ok(Stream(data: None, ..) as stream) -> send(attach(session, stream))
        _ -> send(session)
      }
    _ -> send(session)
  }
}

fn frame(kind: Int, flags: Int, stream: Int, payload: BitArray) -> BitArray {
  let size = bit_array.byte_size(payload)
  <<size:24, kind, flags, stream:32, payload:bits>>
}

fn put_out(session: Session, bytes: BitArray) -> Session {
  Session(..session, output: [bytes, ..session.output])
}

fn put_all_out(session: Session, pieces: List(BitArray)) -> Session {
  list.fold(pieces, session, put_out)
}

fn send_frame(session: Session, item: Frame) -> #(Sending, Session) {
  let closing = is_closing(session)
  case item {
    RequestFrame(stream: id, headers:, canceled:, ..) -> {
      let session = open(session, id, Initial)
      let goaway = session.goaway
      let fits = fits(session, headers, 5)
      let fail = fn(error, code) {
        #(
          NotSent(id, 1, error),
          Session(..session, sent: [Close(id, code), ..session.sent]),
        )
      }
      case canceled {
        Some(code) -> fail(stream_closing, code)
        None if goaway.received || goaway.last ->
          fail(not_allowed, refused_stream)
        None if !fits -> fail(frame_size, refused_stream)
        None -> send(send_request(session, item))
      }
    }
    HeadersFrame(stream: id, headers:, ..) ->
      case headers_phase(session, get(session, id)) {
        Error(error) -> #(NotSent(id, 1, error), session)
        Ok(stream) ->
          case fits(session, headers, 5) {
            False -> #(NotSent(id, 1, frame_size), session)
            True -> send(send_more_headers(session, item, stream))
          }
      }
    PromiseFrame(stream: id, promised:, headers:) ->
      case can_promise(session, get(session, id)), fits(session, headers, 0) {
        Ok(Nil), True -> {
          let #(text, encoder) = hpack.encode(session.encoder, headers)
          let text = <<promised:32, text:bits>>
          Session(..session, encoder:, last_sent: promised)
          |> put_headers(5, id, False, text)
          |> send
        }
        checked, _ -> {
          let error = case checked {
            Error(error) -> error
            Ok(Nil) -> frame_size
          }
          let close = Close(promised, internal_error)
          #(
            NotSent(id, 5, error),
            Session(..session, sent: [close, ..session.sent]),
          )
        }
      }
    ResetFrame(stream: id, code:, anyway:) ->
      case get(session, id) {
        _ if closing -> #(NotSent(id, 3, session_closing), session)
        Error(Nil) if !anyway -> send(session)
        _ -> {
          let session = put_out(session, frame(3, 0, id, <<code:32>>))
          send(Session(..session, sent: [Close(id, code), ..session.sent]))
        }
      }
    SettingsFrame(entries) ->
      send(put_out(session, frame(4, 0, 0, pack_settings(entries))))
    SettingsAck -> {
      let session = Session(..session, replies: session.replies - 1)
      case closing {
        True -> #(NotSent(0, 4, session_closing), session)
        False -> send(put_out(session, frame(4, 1, 0, <<>>)))
      }
    }
    PingFrame(ack:, data:) -> {
      let flags = bit(ack)
      let session = Session(..session, replies: session.replies - flags)
      case session.goaway.last {
        True -> #(NotSent(0, 6, session_closing), session)
        False -> send(put_out(session, frame(6, flags, 0, data)))
      }
    }
    GoawayFrame(last_stream:, code:, data:, last:) -> {
      let goaway = session.goaway
      let goaway =
        Goaway(..goaway, sent: True, last_sent: last || goaway.last_sent)
      let payload = <<last_stream:32, code:32, data:bits>>
      let step = CloseAbove(last: last_stream, ours: False)
      let sent = [step, ..session.sent]
      #(
        GoawaySent,
        Session(..session, goaway:, sent:, local_last: last_stream)
          |> put_out(frame(7, 0, 0, payload)),
      )
    }
    WindowFrame(stream: id, more:) ->
      send(send_window(session, id, more, closing))
    AltsvcFrame(stream: id, origin:, value:) ->
      case id, get(session, id) {
        _, _ if closing -> #(NotSent(id, 10, session_closing), session)
        0, _
        | _, Ok(Stream(phase: Initial, ..))
        | _, Ok(Stream(phase: Opening, ..))
        | _, Ok(Stream(phase: Opened, ..))
        | _, Ok(Stream(phase: Reserved, ..))
        -> {
          let size = bit_array.byte_size(origin)
          let payload = <<size:16, origin:bits, value:bits>>
          send(put_out(session, frame(10, 0, id, payload)))
        }
        _, Ok(_) -> #(NotSent(id, 10, stream_closing), session)
        _, Error(Nil) -> #(NotSent(id, 10, stream_closed), session)
      }
    OriginFrame(origins) ->
      case closing {
        True -> #(NotSent(0, 12, session_closing), session)
        False -> {
          let payload =
            list.map(origins, fn(origin) {
              <<bit_array.byte_size(origin):16, origin:bits>>
            })
          send(put_out(session, frame(12, 0, 0, bit_array.concat(payload))))
        }
      }
  }
}

pub fn pack_settings(entries: List(#(Int, Int))) -> BitArray {
  list.map(entries, fn(entry) { <<entry.0:16, entry.1:32>> })
  |> bit_array.concat
}

/// whether headers aren't too long to send, however well they pack
fn fits(session: Session, headers: List(Header), more: Int) -> Bool {
  let size =
    list.fold(headers, 12 + more, fn(size, header) {
      size
      + 12
      + bit_array.byte_size(header.name)
      + bit_array.byte_size(header.value)
    })
  size <= session.options.max_header_block
}

fn send_request(session: Session, item: Frame) -> Session {
  let assert RequestFrame(stream: id, headers:, body:, ..) = item
  let assert Ok(stream) = get(session, id)
  let #(text, encoder) = hpack.encode(session.encoder, headers)
  let message = message.requested(stream.message, headers)
  let stream = Stream(..stream, phase: Opening, message:, wrote: !body)
  Session(..session, encoder:, last_sent: id)
  |> put(stream)
  |> put_headers(1, id, !body, text)
  |> fn(session) {
    Session(..session, sent: [Attach(stream: id, body:), ..session.sent])
  }
}

/// whether headers can go out on a stream, and what it is then
fn headers_phase(
  session: Session,
  stream: Result(Stream, Nil),
) -> Result(Stream, Int) {
  use stream <- result.try(can_send(session, stream))
  let server = session.options.server
  let ours = is_ours(session, stream.id)
  case stream.phase {
    Reserved if !server -> Error(protocol)
    Reserved if session.goaway.received -> Error(not_allowed)
    Reserved -> Ok(Stream(..stream, phase: Opened))
    Opening if server && !ours -> Ok(Stream(..stream, phase: Opened))
    Opened -> Ok(stream)
    Closing -> Error(stream_closing)
    Opening | Initial if ours -> Ok(stream)
    Opening | Initial -> Error(invalid_stream_state)
  }
}

fn can_send(
  session: Session,
  stream: Result(Stream, Nil),
) -> Result(Stream, Int) {
  case stream {
    Error(Nil) -> Error(stream_closed)
    Ok(stream) ->
      case is_closing(session), stream.wrote {
        True, _ -> Error(session_closing)
        False, True -> Error(stream_ended)
        False, False -> Ok(stream)
      }
  }
}

fn can_promise(
  session: Session,
  stream: Result(Stream, Nil),
) -> Result(Nil, Int) {
  use stream <- result.try(can_send(session, stream))
  case stream.phase {
    _ if session.remote.push == 0 -> Error(push_disabled)
    Closing -> Error(stream_closing)
    _ if session.goaway.received -> Error(not_allowed)
    _ -> Ok(Nil)
  }
}

fn send_more_headers(session: Session, item: Frame, stream: Stream) -> Session {
  let assert HeadersFrame(stream: id, headers:, ends:, body:) = item
  let #(text, encoder) = hpack.encode(session.encoder, headers)
  let outgoing = session.outgoing + bit(stream.promised)
  let wrote = stream.wrote || ends
  let step = case wrote && stream.read {
    True -> Close(id, no_error)
    False -> Attach(stream: id, body:)
  }
  Session(..session, encoder:, outgoing:, sent: [step, ..session.sent])
  |> put(Stream(..stream, promised: False, wrote:))
  |> put_headers(1, id, ends, text)
}

/// Headers go on in more frames when one can't hold them.
fn put_headers(
  session: Session,
  kind: Int,
  id: Int,
  ends: Bool,
  text: BitArray,
) -> Session {
  let size = bit_array.byte_size(text)
  let flags = case ends {
    True -> end_stream
    False -> 0
  }
  case text {
    <<first:bytes-size(max_frame), rest:bytes>> if size > max_frame ->
      put_out(session, frame(kind, flags, id, first))
      |> put_out(continuations(id, rest, <<>>))
    _ -> {
      let #(flag, text) = pad(session, text, int.min(max_frame, size + 256))
      put_out(session, frame(kind, flags + end_headers + flag, id, text))
    }
  }
}

fn continuations(id: Int, text: BitArray, out: BitArray) -> BitArray {
  let size = bit_array.byte_size(text)
  case text {
    <<first:bytes-size(max_frame), rest:bytes>> if size > max_frame ->
      continuations(id, rest, <<out:bits, frame(9, 0, id, first):bits>>)
    _ -> <<out:bits, frame(9, end_headers, id, text):bits>>
  }
}

/// how many bytes to add to a frame so as to hide how long its payload is, the
/// one that says how many there are among them
fn padding(session: Session, size: Int, max: Int) -> Int {
  let wanted = case session.options.padding {
    NoPadding -> 0
    Aligned -> { 8 - { size + 9 } % 8 } % 8
    MaxPadding -> max - size
  }
  int.clamp(wanted, 0, int.max(0, max - size))
}

fn pad(session: Session, payload: BitArray, max: Int) -> #(Int, BitArray) {
  case padding(session, bit_array.byte_size(payload), max) {
    0 -> #(0, payload)
    more -> {
      let zeros = more - 1
      #(padded, <<zeros, payload:bits, 0:size(zeros)-unit(8)>>)
    }
  }
}

fn send_window(session: Session, id: Int, more: Int, closing: Bool) -> Session {
  let bytes = frame(8, 0, id, <<more:32>>)
  case id, get(session, id) {
    _, _ if closing -> session
    0, _ -> {
      let window = Window(..session.window, queued: False)
      Session(..session, window:)
      |> put_out(bytes)
      |> consume_connection(0)
    }
    _, Ok(Stream(phase: Opened, ..) as stream)
    | _, Ok(Stream(phase: Opening, ..) as stream)
    | _, Ok(Stream(phase: Initial, ..) as stream)
    -> {
      let window = Window(..stream.window, queued: False)
      let session =
        put(session, Stream(..stream, window:))
        |> put_out(bytes)
      case stream.read {
        True -> session
        False -> consume(session, id, 0)
      }
    }
    _, _ -> session
  }
}

fn send_data(session: Session) -> #(Sending, Session) {
  let turn = first_ready(session.ready)
  let assert Ok(stream) = get(session, turn.3)
  let Stream(id:, ..) = stream
  let session = Session(..session, turn: turn.1)
  let room =
    int.min(max_frame, session.remote.frame_size)
    |> int.min(session.send_window)
    |> int.min(stream.send_window)
  case can_send(session, Ok(stream)), stream.phase {
    Error(_closed), _ | _, Closing | _, Reserved ->
      send(detach(session, stream))
    Ok(_), _ if room <= 0 ->
      send(hold(session, stream, Data(waiting: False, blocked: True)))
    Ok(_), _ ->
      case dict.get(session.bodies, id) {
        Error(Nil) ->
          send(hold(session, stream, Data(waiting: True, blocked: False)))
        Ok(body) -> send_body(session, stream, body, room)
      }
  }
}

fn send_body(
  session: Session,
  stream: Stream,
  body: Body,
  room: Int,
) -> #(Sending, Session) {
  let id = stream.id
  let #(parts, written, body) = take(body, room, [], session.written)
  let size =
    list.fold(parts, 0, fn(sum, part) { sum + bit_array.byte_size(part) })
  let over = body.ended && body.size == 0
  let trailers = over && body.trailers
  let body = Body(..body, trailers: body.trailers && !over)
  let session =
    Session(..session, written:, bodies: dict.insert(session.bodies, id, body))
  case size {
    0 if !over -> #(
      Wants(id),
      hold(session, stream, Data(waiting: True, blocked: False)),
    )
    0 if trailers -> #(Trailers(id), detach(session, stream))
    _ -> {
      let padding = padding(session, size, int.min(room, size + 256))
      let sent = size + padding
      let flag = case padding {
        0 -> 0
        _ -> padded
      }
      let flags = case over && !trailers {
        True -> flag + end_stream
        False -> flag
      }
      let stream =
        Stream(
          ..stream,
          send_window: stream.send_window - sent,
          last_size: sent,
          wrote: over && !trailers,
        )
      let session =
        Session(..session, send_window: session.send_window - sent)
        |> put_out(<<sent:24, 0, flags, id:32>>)
      let session = case padding {
        0 -> put_all_out(session, parts)
        _ ->
          put_out(session, <<{ padding - 1 }>>)
          |> put_all_out(parts)
          |> put_out(<<0:size({ padding - 1 })-unit(8)>>)
      }
      case over {
        False -> send(take_turn(session, stream))
        True -> {
          let session = detach(session, stream)
          case trailers, stream.read {
            True, _ -> #(Trailers(id), session)
            False, True ->
              send(
                Session(..session, sent: [Close(id, no_error), ..session.sent]),
              )
            False, False -> send(session)
          }
        }
      }
    }
  }
}

/// A stream goes on until it is done, unless it asked to take turns.
fn take_turn(session: Session, stream: Stream) -> Session {
  case session.options.server && stream.incremental {
    True -> queue(session, stream)
    False -> put(session, stream)
  }
}

/// up to so many bytes of a body, and the writes that are in them to the end
fn take(
  body: Body,
  room: Int,
  parts: List(BitArray),
  written: List(Int),
) -> #(List(BitArray), List(Int), Body) {
  let done = fn() { #(list.reverse(parts), written, body) }
  case pop(body.writes) {
    Error(Nil) -> done()
    Ok(#(#(data, number), writes)) -> {
      let size = bit_array.byte_size(data)
      case size <= room, data {
        True, _ -> {
          let body = Body(..body, writes:, size: body.size - size)
          take(body, room - size, [data, ..parts], [number, ..written])
        }
        False, <<part:bytes-size(room), rest:bytes>> if room > 0 -> {
          let front = [#(rest, number), ..writes.front]
          let writes = Queue(..writes, front:)
          let body = Body(..body, writes:, size: body.size - room)
          #(list.reverse([part, ..parts]), written, body)
        }
        False, _ -> done()
      }
    }
  }
}

// ---- what there is to know ----

pub fn local(session: Session) -> Settings {
  session.local
}

pub fn remote(session: Session) -> Settings {
  session.remote
}

/// how the connection is, in the order Node keeps it
pub fn state(session: Session) -> List(Int) {
  let window = session.window
  [
    window.size,
    int.max(0, window.received),
    session.next_id,
    int.max(0, window.size - window.received),
    session.last_processed,
    session.send_window,
    queue_size(session.urgent)
      + queue_size(session.regular)
      + queue_size(session.requests),
    hpack.encoder_size(session.encoder),
    hpack.decoder_size(session.decoder),
  ]
}

/// How a stream is, in the order Node keeps it: its state, two weights that
/// are gone, whether each side is done and how much can come in.
pub fn stream_state(session: Session, id: Int) -> List(Int) {
  case get(session, id) {
    Error(Nil) -> [1, 0, 0, 0, 0, 0]
    Ok(stream) -> {
      let Stream(read:, wrote:, promised:, window:, ..) = stream
      let state = case read, wrote {
        True, _ if promised -> 3
        _, True if promised -> 4
        True, _ -> 6
        _, True -> 5
        _, _ -> 2
      }
      let left = int.max(0, window.size - window.received)
      // every stream weighs the same since RFC 9113
      [state, 16, 0, bit(wrote), bit(read), left]
    }
  }
}
