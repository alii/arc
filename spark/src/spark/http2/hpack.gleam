//// HPACK, which packs the headers of HTTP/2 (RFC 7541). What it remembers and
//// what it leaves out is what nghttp2 does, so the bytes are the same.

import gleam/bit_array
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

pub type Header {
  /// a secret is never kept in a table
  Header(name: BitArray, value: BitArray, secret: Bool)
}

const default_size = 4096

/// what an entry costs besides its name and value
const overhead = 32

const fixed_entries = 61

const max_string = 65_536

const max_integer = 0xFFFFFFFF

// ---- the table both sides keep ----

/// The headers sent lately, by the order they came in. An index counts back
/// from the newest.
type Table {
  Table(
    entries: Dict(Int, #(BitArray, BitArray)),
    oldest: Int,
    next: Int,
    size: Int,
    max: Int,
  )
}

fn new_table(max: Int) -> Table {
  Table(entries: dict.new(), oldest: 0, next: 0, size: 0, max:)
}

fn room(name: BitArray, value: BitArray) -> Int {
  overhead + bit_array.byte_size(name) + bit_array.byte_size(value)
}

/// Drops the oldest entries until there is room for so many bytes. Gives what
/// it dropped too.
fn make_room(
  table: Table,
  needed: Int,
  dropped: List(#(Int, #(BitArray, BitArray))),
) -> #(Table, List(#(Int, #(BitArray, BitArray)))) {
  case table.size + needed > table.max, dict.get(table.entries, table.oldest) {
    True, Ok(entry) -> {
      let table =
        Table(
          ..table,
          entries: dict.delete(table.entries, table.oldest),
          oldest: table.oldest + 1,
          size: table.size - room(entry.0, entry.1),
        )
      make_room(table, needed, [#(table.oldest - 1, entry), ..dropped])
    }
    _, _ -> #(table, dropped)
  }
}

/// An entry larger than the table empties it, and isn't kept.
fn add(table: Table, name: BitArray, value: BitArray) -> Table {
  let needed = room(name, value)
  let #(table, _dropped) = make_room(table, needed, [])
  case needed > table.max {
    True -> table
    False ->
      Table(
        ..table,
        entries: dict.insert(table.entries, table.next, #(name, value)),
        next: table.next + 1,
        size: table.size + needed,
      )
  }
}

/// An index starts from 1, and the fixed entries come first.
fn entry(table: Table, index: Int) -> Result(#(BitArray, BitArray), Nil) {
  case index <= fixed_entries {
    True -> option.to_result(fixed(index), Nil)
    False -> dict.get(table.entries, table.next - index + fixed_entries)
  }
}

// ---- reading ----

pub opaque type Decoder {
  Decoder(
    table: Table,
    /// the largest table our settings let the other side use
    allowed: Int,
    /// set once our settings made the table smaller: the next headers must
    /// start by saying so
    shrunk: Option(Int),
  )
}

pub fn decoder() -> Decoder {
  Decoder(table: new_table(default_size), allowed: default_size, shrunk: None)
}

/// our settings for the size of the table, once the other side knows them
pub fn allow(decoder: Decoder, size: Int) -> Decoder {
  let decoder = Decoder(..decoder, allowed: size)
  case decoder.table.max > size {
    True -> {
      let table = Table(..decoder.table, max: size)
      let #(table, _dropped) = make_room(table, 0, [])
      Decoder(..decoder, table:, shrunk: Some(size))
    }
    False -> decoder
  }
}

/// The headers of a whole block. After an error the two sides no longer have
/// the same table, so nothing more can be read.
pub fn decode(
  decoder: Decoder,
  block: BitArray,
) -> Result(#(List(Header), Decoder), Nil) {
  case block, decoder.shrunk {
    <<1:3, size:5, rest:bytes>>, _ -> {
      use #(size, rest) <- result.try(read_integer(size, 31, rest))
      let most =
        int.min(option.unwrap(decoder.shrunk, decoder.allowed), decoder.allowed)
      case size > most {
        True -> Error(Nil)
        False -> {
          let table = Table(..decoder.table, max: size)
          let #(table, _dropped) = make_room(table, 0, [])
          decode(Decoder(..decoder, table:, shrunk: None), rest)
        }
      }
    }
    _, Some(_) -> Error(Nil)
    _, None -> read_headers(decoder, block, [])
  }
}

fn read_headers(
  decoder: Decoder,
  block: BitArray,
  headers: List(Header),
) -> Result(#(List(Header), Decoder), Nil) {
  case block {
    <<>> -> Ok(#(list.reverse(headers), decoder))
    <<1:1, index:7, rest:bytes>> -> {
      use #(index, rest) <- result.try(read_integer(index, 127, rest))
      use #(name, value) <- result.try(entry(decoder.table, index))
      let header = Header(name:, value:, secret: False)
      read_headers(decoder, rest, [header, ..headers])
    }
    <<1:2, index:6, rest:bytes>> -> {
      use #(name, value, rest) <- result.try(read_header(
        decoder.table,
        index,
        63,
        rest,
      ))
      let decoder = Decoder(..decoder, table: add(decoder.table, name, value))
      let header = Header(name:, value:, secret: False)
      read_headers(decoder, rest, [header, ..headers])
    }
    <<kind:4, index:4, rest:bytes>> if kind < 2 -> {
      use #(name, value, rest) <- result.try(read_header(
        decoder.table,
        index,
        15,
        rest,
      ))
      let header = Header(name:, value:, secret: kind == 1)
      read_headers(decoder, rest, [header, ..headers])
    }
    _ -> Error(Nil)
  }
}

/// a header whose name may be in the table, and whose value isn't
fn read_header(
  table: Table,
  index: Int,
  full: Int,
  rest: BitArray,
) -> Result(#(BitArray, BitArray, BitArray), Nil) {
  use #(name, rest) <- result.try(case index {
    0 -> read_string(rest)
    _ -> {
      use #(index, rest) <- result.try(read_integer(index, full, rest))
      use #(name, _value) <- result.map(entry(table, index))
      #(name, rest)
    }
  })
  use #(value, rest) <- result.map(read_string(rest))
  #(name, value, rest)
}

/// A number's first bits share a byte with something else. When all of them
/// are set, more bytes follow.
fn read_integer(
  first: Int,
  full: Int,
  rest: BitArray,
) -> Result(#(Int, BitArray), Nil) {
  case first < full {
    True -> Ok(#(first, rest))
    False -> read_more(rest, full, 1)
  }
}

fn read_more(
  bytes: BitArray,
  sum: Int,
  unit: Int,
) -> Result(#(Int, BitArray), Nil) {
  case bytes {
    <<more:1, digit:7, rest:bytes>> if unit <= max_integer -> {
      let sum = sum + digit * unit
      case sum > max_integer, more {
        True, _ -> Error(Nil)
        False, 0 -> Ok(#(sum, rest))
        False, _ -> read_more(rest, sum, unit * 128)
      }
    }
    _ -> Error(Nil)
  }
}

fn read_string(bytes: BitArray) -> Result(#(BitArray, BitArray), Nil) {
  case bytes {
    <<packed:1, size:7, rest:bytes>> -> {
      use #(size, rest) <- result.try(read_integer(size, 127, rest))
      case rest {
        <<text:bytes-size(size), rest:bytes>> if size <= max_string ->
          case packed {
            0 -> Ok(#(text, rest))
            _ -> {
              use text <- result.map(read_symbols(text, <<>>))
              #(text, rest)
            }
          }
        _ -> Error(Nil)
      }
    }
    _ -> Error(Nil)
  }
}

// ---- writing ----

pub opaque type Encoder {
  Encoder(
    table: Table,
    /// where the newest entry with a name, or with a name and a value, is
    names: Dict(BitArray, Int),
    headers: Dict(#(BitArray, BitArray), Int),
    /// the largest table we use, whatever the other side allows
    limit: Int,
    /// the smallest the table has been since the last headers, if its size
    /// changed
    resized: Option(Int),
    codes: BitArray,
  )
}

pub fn encoder(limit: Int) -> Encoder {
  Encoder(
    table: new_table(int.min(limit, default_size)),
    names: dict.new(),
    headers: dict.new(),
    limit:,
    resized: case limit < default_size {
      True -> Some(max_integer)
      False -> None
    },
    codes: codes(),
  )
}

/// the size of the table in the other side's settings
pub fn resize(encoder: Encoder, size: Int) -> Encoder {
  let max = int.min(size, encoder.limit)
  let resized = int.min(option.unwrap(encoder.resized, max_integer), max)
  let table = Table(..encoder.table, max:)
  forget(Encoder(..encoder, table:, resized: Some(resized)), 0)
}

/// makes room for so many bytes in the table
fn forget(encoder: Encoder, needed: Int) -> Encoder {
  let #(table, dropped) = make_room(encoder.table, needed, [])
  use encoder, #(number, #(name, _) as header) <- list.fold(
    dropped,
    Encoder(..encoder, table:),
  )
  Encoder(
    ..encoder,
    names: delete_if(encoder.names, name, number),
    headers: delete_if(encoder.headers, header, number),
  )
}

fn delete_if(places: Dict(key, Int), key: key, number: Int) -> Dict(key, Int) {
  case dict.get(places, key) == Ok(number) {
    True -> dict.delete(places, key)
    False -> places
  }
}

pub fn encode(encoder: Encoder, headers: List(Header)) -> #(BitArray, Encoder) {
  let max = encoder.table.max
  let sizes = case encoder.resized {
    Some(smallest) if smallest < max -> <<
      integer(1, 3, smallest):bits,
      integer(1, 3, max):bits,
    >>
    Some(_) -> integer(1, 3, max)
    None -> <<>>
  }
  use #(block, encoder), header <- list.fold(headers, #(
    sizes,
    Encoder(..encoder, resized: None),
  ))
  let #(bytes, encoder) = encode_header(encoder, header)
  #(<<block:bits, bytes:bits>>, encoder)
}

type Keep {
  Keep
  Leave
  Never
}

fn encode_header(encoder: Encoder, header: Header) -> #(BitArray, Encoder) {
  let keep = keep(encoder, header)
  case find(encoder, header, keep) {
    #(index, True) -> #(integer(1, 1, index), encoder)
    #(index, False) -> {
      let Header(name:, value:, ..) = header
      let first = case keep {
        Keep -> integer(1, 2, index)
        Leave -> integer(0, 4, index)
        Never -> integer(1, 4, index)
      }
      let name = case index {
        0 -> string(encoder.codes, name)
        _ -> <<>>
      }
      let bytes = <<
        first:bits,
        name:bits,
        string(encoder.codes, value):bits,
      >>
      case keep {
        Keep -> #(bytes, remember(encoder, header))
        Leave | Never -> #(bytes, encoder)
      }
    }
  }
}

fn keep(encoder: Encoder, header: Header) -> Keep {
  let Header(name:, value:, secret:) = header
  case name {
    _ if secret -> Never
    <<"authorization":utf8>> -> Never
    <<":path":utf8>>
    | <<"age":utf8>>
    | <<"content-length":utf8>>
    | <<"etag":utf8>>
    | <<"if-modified-since":utf8>>
    | <<"if-none-match":utf8>>
    | <<"location":utf8>>
    | <<"set-cookie":utf8>> -> Leave
    _ -> {
      // a short cookie could be guessed by watching what the table matches
      let short = bit_array.byte_size(value) < 20
      let large = room(name, value) > encoder.table.max * 3 / 4
      case name {
        <<"cookie":utf8>> if short -> Never
        _ if large -> Leave
        _ -> Keep
      }
    }
  }
}

/// The index to write for a header, 0 if its name isn't in the tables, and
/// whether the value is there too.
fn find(encoder: Encoder, header: Header, keep: Keep) -> #(Int, Bool) {
  let Header(name:, value:, ..) = header
  let index = fn(number) { fixed_entries + encoder.table.next - number }
  let exact = case keep {
    Never -> Error(Nil)
    Keep | Leave -> dict.get(encoder.headers, #(name, value))
  }
  case exact, fixed_index(name) {
    Ok(number), _ -> #(index(number), True)
    Error(Nil), Some(first) ->
      case keep {
        Never -> #(first, False)
        Keep | Leave -> find_fixed(first, first, name, value)
      }
    Error(Nil), None ->
      case dict.get(encoder.names, name) {
        Ok(number) -> #(index(number), False)
        Error(Nil) -> #(0, False)
      }
  }
}

fn find_fixed(
  first: Int,
  index: Int,
  name: BitArray,
  value: BitArray,
) -> #(Int, Bool) {
  case fixed(index) {
    Some(entry) if entry == #(name, value) -> #(index, True)
    Some(#(other, _)) if other == name ->
      find_fixed(first, index + 1, name, value)
    _ -> #(first, False)
  }
}

fn remember(encoder: Encoder, header: Header) -> Encoder {
  let Header(name:, value:, ..) = header
  let encoder = forget(encoder, room(name, value))
  let number = encoder.table.next
  let table = add(encoder.table, name, value)
  case table.next == number {
    True -> Encoder(..encoder, table:)
    False ->
      Encoder(
        ..encoder,
        table:,
        names: dict.insert(encoder.names, name, number),
        headers: dict.insert(encoder.headers, #(name, value), number),
      )
  }
}

/// a number after so many bits that say what it is for
fn integer(kind: Int, bits: Int, number: Int) -> BitArray {
  let size = 8 - bits
  let full = int.bitwise_shift_left(1, size) - 1
  case number < full {
    True -> <<kind:size(bits), number:size(size)>>
    False -> more(<<kind:size(bits), full:size(size)>>, number - full)
  }
}

fn more(bytes: BitArray, number: Int) -> BitArray {
  case number < 128 {
    True -> <<bytes:bits, number>>
    False -> more(<<bytes:bits, 1:1, { number % 128 }:7>>, number / 128)
  }
}

fn string(codes: BitArray, text: BitArray) -> BitArray {
  let packed = pack(codes, text, <<>>)
  let size = bit_array.byte_size(packed)
  case size < bit_array.byte_size(text) {
    True -> <<integer(1, 1, size):bits, packed:bits>>
    False -> <<integer(0, 1, bit_array.byte_size(text)):bits, text:bits>>
  }
}

/// the codes of the bytes, and then ones up to the end of the last byte
fn pack(codes: BitArray, text: BitArray, packed: BitArray) -> BitArray {
  case text {
    <<byte, rest:bytes>> -> {
      let at = byte * 8
      let assert <<_:bytes-size(at), size:32, code:32, _:bytes>> = codes
      pack(codes, rest, <<packed:bits, code:size(size)>>)
    }
    _ -> {
      let left = { 8 - bit_array.bit_size(packed) % 8 } % 8
      <<packed:bits, 0xFF:size(left)>>
    }
  }
}

// ---- the codes of bytes ----

/// every byte in the order of its code: by length, then by value
const symbols = <<
  48,
  49,
  50,
  97,
  99,
  101,
  105,
  111,
  115,
  116,
  32,
  37,
  45,
  46,
  47,
  51,
  52,
  53,
  54,
  55,
  56,
  57,
  61,
  65,
  95,
  98,
  100,
  102,
  103,
  104,
  108,
  109,
  110,
  112,
  114,
  117,
  58,
  66,
  67,
  68,
  69,
  70,
  71,
  72,
  73,
  74,
  75,
  76,
  77,
  78,
  79,
  80,
  81,
  82,
  83,
  84,
  85,
  86,
  87,
  89,
  106,
  107,
  113,
  118,
  119,
  120,
  121,
  122,
  38,
  42,
  44,
  59,
  88,
  90,
  33,
  34,
  40,
  41,
  63,
  39,
  43,
  124,
  35,
  62,
  0,
  36,
  64,
  91,
  93,
  126,
  94,
  125,
  60,
  96,
  123,
  92,
  195,
  208,
  128,
  130,
  131,
  162,
  184,
  194,
  224,
  226,
  153,
  161,
  167,
  172,
  176,
  177,
  179,
  209,
  216,
  217,
  227,
  229,
  230,
  129,
  132,
  133,
  134,
  136,
  146,
  154,
  156,
  160,
  163,
  164,
  169,
  170,
  173,
  178,
  181,
  185,
  186,
  187,
  189,
  190,
  196,
  198,
  228,
  232,
  233,
  1,
  135,
  137,
  138,
  139,
  140,
  141,
  143,
  147,
  149,
  150,
  151,
  152,
  155,
  157,
  158,
  165,
  166,
  168,
  174,
  175,
  180,
  182,
  183,
  188,
  191,
  197,
  231,
  239,
  9,
  142,
  144,
  145,
  148,
  159,
  171,
  206,
  215,
  225,
  236,
  237,
  199,
  207,
  234,
  235,
  192,
  193,
  200,
  201,
  202,
  205,
  210,
  213,
  218,
  219,
  238,
  240,
  242,
  243,
  255,
  203,
  204,
  211,
  212,
  214,
  221,
  222,
  223,
  241,
  244,
  245,
  246,
  247,
  248,
  250,
  251,
  252,
  253,
  254,
  2,
  3,
  4,
  5,
  6,
  7,
  8,
  11,
  12,
  14,
  15,
  16,
  17,
  18,
  19,
  20,
  21,
  23,
  24,
  25,
  26,
  27,
  28,
  29,
  30,
  31,
  127,
  220,
  249,
  10,
  13,
  22,
>>

fn read_symbols(bits: BitArray, text: BitArray) -> Result(BitArray, Nil) {
  case bits {
    <<code:5, rest:bits>> if code < 10 ->
      read_symbols(rest, <<text:bits, symbol(code)>>)
    <<code:6, rest:bits>> if code < 46 ->
      read_symbols(rest, <<text:bits, symbol(code - 10)>>)
    <<code:7, rest:bits>> if code < 124 ->
      read_symbols(rest, <<text:bits, symbol(code - 56)>>)
    <<code:8, rest:bits>> if code < 254 ->
      read_symbols(rest, <<text:bits, symbol(code - 180)>>)
    <<code:10, rest:bits>> if code < 1021 ->
      read_symbols(rest, <<text:bits, symbol(code - 942)>>)
    <<code:11, rest:bits>> if code < 2045 ->
      read_symbols(rest, <<text:bits, symbol(code - 1963)>>)
    <<code:12, rest:bits>> if code < 4092 ->
      read_symbols(rest, <<text:bits, symbol(code - 4008)>>)
    <<code:13, rest:bits>> if code < 8190 ->
      read_symbols(rest, <<text:bits, symbol(code - 8100)>>)
    <<code:14, rest:bits>> if code < 16_382 ->
      read_symbols(rest, <<text:bits, symbol(code - 16_290)>>)
    <<code:15, rest:bits>> if code < 32_767 ->
      read_symbols(rest, <<text:bits, symbol(code - 32_672)>>)
    <<code:19, rest:bits>> if code < 524_275 ->
      read_symbols(rest, <<text:bits, symbol(code - 524_177)>>)
    <<code:20, rest:bits>> if code < 1_048_558 ->
      read_symbols(rest, <<text:bits, symbol(code - 1_048_452)>>)
    <<code:21, rest:bits>> if code < 2_097_129 ->
      read_symbols(rest, <<text:bits, symbol(code - 2_097_010)>>)
    <<code:22, rest:bits>> if code < 4_194_284 ->
      read_symbols(rest, <<text:bits, symbol(code - 4_194_139)>>)
    <<code:23, rest:bits>> if code < 8_388_597 ->
      read_symbols(rest, <<text:bits, symbol(code - 8_388_423)>>)
    <<code:24, rest:bits>> if code < 16_777_206 ->
      read_symbols(rest, <<text:bits, symbol(code - 16_777_020)>>)
    <<code:25, rest:bits>> if code < 33_554_416 ->
      read_symbols(rest, <<text:bits, symbol(code - 33_554_226)>>)
    <<code:26, rest:bits>> if code < 67_108_847 ->
      read_symbols(rest, <<text:bits, symbol(code - 67_108_642)>>)
    <<code:27, rest:bits>> if code < 134_217_713 ->
      read_symbols(rest, <<text:bits, symbol(code - 134_217_489)>>)
    <<code:28, rest:bits>> if code < 268_435_455 ->
      read_symbols(rest, <<text:bits, symbol(code - 268_435_202)>>)
    <<code:30, rest:bits>> if code < 1_073_741_823 ->
      read_symbols(rest, <<text:bits, symbol(code - 1_073_741_567)>>)
    _ ->
      case bits {
        <<>>
        | <<1:1>>
        | <<3:2>>
        | <<7:3>>
        | <<15:4>>
        | <<31:5>>
        | <<63:6>>
        | <<127:7>> -> Ok(text)
        _ -> Error(Nil)
      }
  }
}

/// the length and the code of every byte, in 32 bits each
fn codes() -> BitArray {
  [
    group(5, 0, 0, 10),
    group(6, 20, 10, 26),
    group(7, 92, 36, 32),
    group(8, 248, 68, 6),
    group(10, 1016, 74, 5),
    group(11, 2042, 79, 3),
    group(12, 4090, 82, 2),
    group(13, 8184, 84, 6),
    group(14, 16_380, 90, 2),
    group(15, 32_764, 92, 3),
    group(19, 524_272, 95, 3),
    group(20, 1_048_550, 98, 8),
    group(21, 2_097_116, 106, 13),
    group(22, 4_194_258, 119, 26),
    group(23, 8_388_568, 145, 29),
    group(24, 16_777_194, 174, 12),
    group(25, 33_554_412, 186, 4),
    group(26, 67_108_832, 190, 15),
    group(27, 134_217_694, 205, 19),
    group(28, 268_435_426, 224, 29),
    group(30, 1_073_741_820, 253, 3),
  ]
  |> list.flatten
  |> list.sort(fn(a, b) { int.compare(a.0, b.0) })
  |> list.map(fn(entry) { entry.1 })
  |> bit_array.concat
}

/// bytes whose codes have the same length follow each other in `symbols`
fn group(
  size: Int,
  first: Int,
  from: Int,
  count: Int,
) -> List(#(Int, BitArray)) {
  use codes, step <- int.range(0, count, [])
  [#(symbol(from + step), <<size:32, { first + step }:32>>), ..codes]
}

fn symbol(index: Int) -> Int {
  let assert <<_:bytes-size(index), byte, _:bytes>> = symbols
  byte
}

// ---- the entries that are always there ----

fn fixed_index(name: BitArray) -> Option(Int) {
  case name {
    <<":authority":utf8>> -> Some(1)
    <<":method":utf8>> -> Some(2)
    <<":path":utf8>> -> Some(4)
    <<":scheme":utf8>> -> Some(6)
    <<":status":utf8>> -> Some(8)
    <<"accept-charset":utf8>> -> Some(15)
    <<"accept-encoding":utf8>> -> Some(16)
    <<"accept-language":utf8>> -> Some(17)
    <<"accept-ranges":utf8>> -> Some(18)
    <<"accept":utf8>> -> Some(19)
    <<"access-control-allow-origin":utf8>> -> Some(20)
    <<"age":utf8>> -> Some(21)
    <<"allow":utf8>> -> Some(22)
    <<"authorization":utf8>> -> Some(23)
    <<"cache-control":utf8>> -> Some(24)
    <<"content-disposition":utf8>> -> Some(25)
    <<"content-encoding":utf8>> -> Some(26)
    <<"content-language":utf8>> -> Some(27)
    <<"content-length":utf8>> -> Some(28)
    <<"content-location":utf8>> -> Some(29)
    <<"content-range":utf8>> -> Some(30)
    <<"content-type":utf8>> -> Some(31)
    <<"cookie":utf8>> -> Some(32)
    <<"date":utf8>> -> Some(33)
    <<"etag":utf8>> -> Some(34)
    <<"expect":utf8>> -> Some(35)
    <<"expires":utf8>> -> Some(36)
    <<"from":utf8>> -> Some(37)
    <<"host":utf8>> -> Some(38)
    <<"if-match":utf8>> -> Some(39)
    <<"if-modified-since":utf8>> -> Some(40)
    <<"if-none-match":utf8>> -> Some(41)
    <<"if-range":utf8>> -> Some(42)
    <<"if-unmodified-since":utf8>> -> Some(43)
    <<"last-modified":utf8>> -> Some(44)
    <<"link":utf8>> -> Some(45)
    <<"location":utf8>> -> Some(46)
    <<"max-forwards":utf8>> -> Some(47)
    <<"proxy-authenticate":utf8>> -> Some(48)
    <<"proxy-authorization":utf8>> -> Some(49)
    <<"range":utf8>> -> Some(50)
    <<"referer":utf8>> -> Some(51)
    <<"refresh":utf8>> -> Some(52)
    <<"retry-after":utf8>> -> Some(53)
    <<"server":utf8>> -> Some(54)
    <<"set-cookie":utf8>> -> Some(55)
    <<"strict-transport-security":utf8>> -> Some(56)
    <<"transfer-encoding":utf8>> -> Some(57)
    <<"user-agent":utf8>> -> Some(58)
    <<"vary":utf8>> -> Some(59)
    <<"via":utf8>> -> Some(60)
    <<"www-authenticate":utf8>> -> Some(61)
    _ -> None
  }
}

fn fixed(index: Int) -> Option(#(BitArray, BitArray)) {
  case index {
    1 -> Some(#(<<":authority":utf8>>, <<>>))
    2 -> Some(#(<<":method":utf8>>, <<"GET":utf8>>))
    3 -> Some(#(<<":method":utf8>>, <<"POST":utf8>>))
    4 -> Some(#(<<":path":utf8>>, <<"/":utf8>>))
    5 -> Some(#(<<":path":utf8>>, <<"/index.html":utf8>>))
    6 -> Some(#(<<":scheme":utf8>>, <<"http":utf8>>))
    7 -> Some(#(<<":scheme":utf8>>, <<"https":utf8>>))
    8 -> Some(#(<<":status":utf8>>, <<"200":utf8>>))
    9 -> Some(#(<<":status":utf8>>, <<"204":utf8>>))
    10 -> Some(#(<<":status":utf8>>, <<"206":utf8>>))
    11 -> Some(#(<<":status":utf8>>, <<"304":utf8>>))
    12 -> Some(#(<<":status":utf8>>, <<"400":utf8>>))
    13 -> Some(#(<<":status":utf8>>, <<"404":utf8>>))
    14 -> Some(#(<<":status":utf8>>, <<"500":utf8>>))
    15 -> Some(#(<<"accept-charset":utf8>>, <<>>))
    16 -> Some(#(<<"accept-encoding":utf8>>, <<"gzip, deflate":utf8>>))
    17 -> Some(#(<<"accept-language":utf8>>, <<>>))
    18 -> Some(#(<<"accept-ranges":utf8>>, <<>>))
    19 -> Some(#(<<"accept":utf8>>, <<>>))
    20 -> Some(#(<<"access-control-allow-origin":utf8>>, <<>>))
    21 -> Some(#(<<"age":utf8>>, <<>>))
    22 -> Some(#(<<"allow":utf8>>, <<>>))
    23 -> Some(#(<<"authorization":utf8>>, <<>>))
    24 -> Some(#(<<"cache-control":utf8>>, <<>>))
    25 -> Some(#(<<"content-disposition":utf8>>, <<>>))
    26 -> Some(#(<<"content-encoding":utf8>>, <<>>))
    27 -> Some(#(<<"content-language":utf8>>, <<>>))
    28 -> Some(#(<<"content-length":utf8>>, <<>>))
    29 -> Some(#(<<"content-location":utf8>>, <<>>))
    30 -> Some(#(<<"content-range":utf8>>, <<>>))
    31 -> Some(#(<<"content-type":utf8>>, <<>>))
    32 -> Some(#(<<"cookie":utf8>>, <<>>))
    33 -> Some(#(<<"date":utf8>>, <<>>))
    34 -> Some(#(<<"etag":utf8>>, <<>>))
    35 -> Some(#(<<"expect":utf8>>, <<>>))
    36 -> Some(#(<<"expires":utf8>>, <<>>))
    37 -> Some(#(<<"from":utf8>>, <<>>))
    38 -> Some(#(<<"host":utf8>>, <<>>))
    39 -> Some(#(<<"if-match":utf8>>, <<>>))
    40 -> Some(#(<<"if-modified-since":utf8>>, <<>>))
    41 -> Some(#(<<"if-none-match":utf8>>, <<>>))
    42 -> Some(#(<<"if-range":utf8>>, <<>>))
    43 -> Some(#(<<"if-unmodified-since":utf8>>, <<>>))
    44 -> Some(#(<<"last-modified":utf8>>, <<>>))
    45 -> Some(#(<<"link":utf8>>, <<>>))
    46 -> Some(#(<<"location":utf8>>, <<>>))
    47 -> Some(#(<<"max-forwards":utf8>>, <<>>))
    48 -> Some(#(<<"proxy-authenticate":utf8>>, <<>>))
    49 -> Some(#(<<"proxy-authorization":utf8>>, <<>>))
    50 -> Some(#(<<"range":utf8>>, <<>>))
    51 -> Some(#(<<"referer":utf8>>, <<>>))
    52 -> Some(#(<<"refresh":utf8>>, <<>>))
    53 -> Some(#(<<"retry-after":utf8>>, <<>>))
    54 -> Some(#(<<"server":utf8>>, <<>>))
    55 -> Some(#(<<"set-cookie":utf8>>, <<>>))
    56 -> Some(#(<<"strict-transport-security":utf8>>, <<>>))
    57 -> Some(#(<<"transfer-encoding":utf8>>, <<>>))
    58 -> Some(#(<<"user-agent":utf8>>, <<>>))
    59 -> Some(#(<<"vary":utf8>>, <<>>))
    60 -> Some(#(<<"via":utf8>>, <<>>))
    61 -> Some(#(<<"www-authenticate":utf8>>, <<>>))
    _ -> None
  }
}

// ---- what there is to know ----

/// how many bytes the headers kept for reading and for writing take
pub fn decoder_size(decoder: Decoder) -> Int {
  decoder.table.size
}

pub fn encoder_size(encoder: Encoder) -> Int {
  encoder.table.size
}
