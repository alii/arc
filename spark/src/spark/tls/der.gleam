//// DER, which certificates and keys are written in

import gleam/bit_array
import gleam/int
import gleam/list
import gleam/result
import gleam/string

/// `tag` is the whole first byte, so 0x30 is a sequence and 0xa0 is the first
/// of a sequence's numbered parts
pub type Der {
  Der(tag: Int, content: BitArray, whole: BitArray)
}

/// the first value, and the bytes after it
pub fn first(bytes: BitArray) -> Result(#(Der, BitArray), Nil) {
  use #(tag, header, size) <- result.try(case bytes {
    <<tag, 0:1, size:7, _:bits>> -> Ok(#(tag, 2, size))
    <<tag, 1:1, count:7, rest:bits>> if count > 0 && count <= 4 -> {
      let bits = count * 8
      case rest {
        <<size:size(bits), _:bits>> -> Ok(#(tag, 2 + count, size))
        _ -> Error(Nil)
      }
    }
    _ -> Error(Nil)
  })
  case bytes {
    <<_:bytes-size(header), content:bytes-size(size), rest:bytes>> -> {
      use whole <- result.map(bit_array.slice(bytes, 0, header + size))
      #(Der(tag:, content:, whole:), rest)
    }
    _ -> Error(Nil)
  }
}

/// the values that follow each other in these bytes, such as the content of a
/// sequence
pub fn all(bytes: BitArray) -> Result(List(Der), Nil) {
  all_loop(bytes, [])
}

fn all_loop(bytes: BitArray, done: List(Der)) -> Result(List(Der), Nil) {
  case bytes {
    <<>> -> Ok(list.reverse(done))
    _ -> {
      use #(der, rest) <- result.try(first(bytes))
      all_loop(rest, [der, ..done])
    }
  }
}

/// what is in the value, if it has this tag
pub fn open(der: Der, tag: Int) -> Result(List(Der), Nil) {
  case der.tag == tag {
    True -> all(der.content)
    False -> Error(Nil)
  }
}

/// an object identifier, such as "2.5.4.3"
pub fn oid(content: BitArray) -> String {
  case oid_numbers(content, 0, []) {
    [] -> ""
    [start, ..rest] -> {
      let top = int.min(start / 40, 2)
      [top, start - top * 40, ..rest]
      |> list.map(int.to_string)
      |> string.join(".")
    }
  }
}

fn oid_numbers(content: BitArray, sum: Int, done: List(Int)) -> List(Int) {
  case content {
    <<1:1, part:7, rest:bits>> -> oid_numbers(rest, sum * 128 + part, done)
    <<0:1, part:7, rest:bits>> ->
      oid_numbers(rest, 0, [sum * 128 + part, ..done])
    _ -> list.reverse(done)
  }
}

/// the bytes of a bit string
pub fn bit_string(der: Der) -> Result(BitArray, Nil) {
  case der {
    Der(tag: 0x03, content: <<_unused, bytes:bytes>>, ..) -> Ok(bytes)
    _ -> Error(Nil)
  }
}

/// a whole number that isn't negative
pub fn integer(der: Der) -> Result(Int, Nil) {
  case der.tag {
    0x02 | 0x0a -> Ok(number(der.content))
    _ -> Error(Nil)
  }
}

/// the same for one that can be below zero
pub fn signed_integer(der: Der) -> Result(Int, Nil) {
  use number <- result.map(integer(der))
  case der.content {
    <<1:1, _:bits>> ->
      number - int.bitwise_shift_left(1, bit_array.bit_size(der.content))
    _ -> number
  }
}

/// the same number without the zeros before it
pub fn trim_zeros(content: BitArray) -> BitArray {
  case content {
    <<0, rest:bytes>> -> trim_zeros(rest)
    _ -> content
  }
}

/// text in any of the ways DER has for it
pub fn text(der: Der) -> Result(String, Nil) {
  case der.tag {
    // utf-16 and utf-32
    0x1e -> from_units(der.content, 16, "")
    0x1c -> from_units(der.content, 32, "")
    // printable, ia5, visible, numeric and the rest are ascii or are utf-8
    _ ->
      case bit_array.to_string(der.content) {
        Ok(text) -> Ok(text)
        Error(Nil) -> from_units(der.content, 8, "")
      }
  }
}

fn from_units(
  content: BitArray,
  size: Int,
  done: String,
) -> Result(String, Nil) {
  case content {
    <<>> -> Ok(done)
    <<unit:size(size), rest:bits>> -> {
      use codepoint <- result.try(string.utf_codepoint(unit))
      from_units(rest, size, done <> string.from_utf_codepoints([codepoint]))
    }
    _ -> Error(Nil)
  }
}

// ---- writing ----

/// one value: its tag, its size and what's in it
pub fn write(tag: Int, parts: List(BitArray)) -> BitArray {
  let content = bit_array.concat(parts)
  let size = bit_array.byte_size(content)
  case size < 128 {
    True -> <<tag, size, content:bits>>
    False -> {
      let size = trim_zeros(<<size:32>>)
      let count = bit_array.byte_size(size)
      <<tag, 1:1, count:7, size:bits, content:bits>>
    }
  }
}

pub fn sequence(parts: List(BitArray)) -> BitArray {
  write(0x30, parts)
}

pub fn write_integer(number: Int) -> BitArray {
  case unsigned_bytes(int.max(number, 0)) {
    _ if number < 0 -> {
      let size = bit_array.byte_size(unsigned_bytes(-number * 2 - 1))
      write(0x02, [<<number:size({ size * 8 })>>])
    }
    <<1:1, _:bits>> as bytes -> write(0x02, [<<0>>, bytes])
    <<>> -> write(0x02, [<<0>>])
    bytes -> write(0x02, [bytes])
  }
}

pub fn write_octets(bytes: BitArray) -> BitArray {
  write(0x04, [bytes])
}

pub fn write_bits(bytes: BitArray) -> BitArray {
  write(0x03, [<<0>>, bytes])
}

pub const null = <<0x05, 0x00>>

/// `name` is as `oid` gives it
pub fn write_oid(name: String) -> BitArray {
  let numbers =
    string.split(name, ".")
    |> list.map(fn(number) { int.parse(number) |> result.unwrap(0) })
  case numbers {
    [top, next, ..rest] ->
      write(0x06, list.map([top * 40 + next, ..rest], oid_number))
    _ -> write(0x06, [])
  }
}

fn oid_number(number: Int) -> BitArray {
  oid_bytes(number / 128, <<0:1, { number % 128 }:7>>)
}

fn oid_bytes(number: Int, done: BitArray) -> BitArray {
  case number {
    0 -> done
    _ -> oid_bytes(number / 128, <<1:1, { number % 128 }:7, done:bits>>)
  }
}

/// a number's bytes with the biggest first, and none of them for zero
pub fn unsigned_bytes(number: Int) -> BitArray {
  encode_unsigned(number) |> trim_zeros
}

/// the same with zeros before it, up to `size` bytes
pub fn padded(number: Int, size: Int) -> BitArray {
  <<number:size({ size * 8 })>>
}

pub fn number(bytes: BitArray) -> Int {
  case bytes {
    <<>> -> 0
    _ -> decode_unsigned(bytes)
  }
}

@external(erlang, "binary", "encode_unsigned")
fn encode_unsigned(number: Int) -> BitArray

@external(erlang, "binary", "decode_unsigned")
fn decode_unsigned(bytes: BitArray) -> Int
