//// Whole numbers written seven bits to a byte, low bits first, with the top bit
//// set on every byte but the last.

import gleam/list

/// `packed` with `number` after it
pub fn put(packed: BitArray, number: Int) -> BitArray {
  case number < 128 {
    True -> <<packed:bits, number>>
    False -> put(<<packed:bits, { number % 128 + 128 }>>, number / 128)
  }
}

/// the number that `packed` starts with, and what comes after it
pub fn take(packed: BitArray) -> Result(#(Int, BitArray), Nil) {
  take_rest(packed, 0, 1)
}

fn take_rest(
  packed: BitArray,
  low: Int,
  scale: Int,
) -> Result(#(Int, BitArray), Nil) {
  case packed {
    <<byte, rest:bits>> if byte < 128 -> Ok(#(low + byte * scale, rest))
    <<byte, rest:bits>> ->
      take_rest(rest, low + { byte - 128 } * scale, scale * 128)
    _ -> Error(Nil)
  }
}

/// the `count` numbers that `packed` starts with, and what comes after them
pub fn take_many(
  packed: BitArray,
  count: Int,
) -> Result(#(List(Int), BitArray), Nil) {
  take_more(packed, count, 0, 1, [])
}

/// the numbers that come after their count, and what comes after them
pub fn take_list(packed: BitArray) -> Result(#(List(Int), BitArray), Nil) {
  take_counted(packed, 0, 1)
}

fn take_counted(
  packed: BitArray,
  low: Int,
  scale: Int,
) -> Result(#(List(Int), BitArray), Nil) {
  case packed {
    <<byte, rest:bits>> if byte < 128 ->
      take_more(rest, low + byte * scale, 0, 1, [])
    <<byte, rest:bits>> ->
      take_counted(rest, low + { byte - 128 } * scale, scale * 128)
    _ -> Error(Nil)
  }
}

fn take_more(
  packed: BitArray,
  count: Int,
  low: Int,
  scale: Int,
  taken: List(Int),
) -> Result(#(List(Int), BitArray), Nil) {
  case count, packed {
    0, _ -> Ok(#(list.reverse(taken), packed))
    _, <<byte, rest:bits>> if byte < 128 ->
      take_more(rest, count - 1, 0, 1, [low + byte * scale, ..taken])
    _, <<byte, rest:bits>> ->
      take_more(rest, count, low + { byte - 128 } * scale, scale * 128, taken)
    _, _ -> Error(Nil)
  }
}

/// `bytes` with those of `number` in front of them
pub fn prepend(bytes: List(Int), number: Int) -> List(Int) {
  case number < 128 {
    True -> [number, ..bytes]
    False -> [number % 128 + 128, ..prepend(bytes, number / 128)]
  }
}

/// how many bytes a number takes
pub fn width(number: Int) -> Int {
  case number < 128 {
    True -> 1
    False -> 1 + width(number / 128)
  }
}
