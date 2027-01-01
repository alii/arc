//// Whole numbers written seven bits to a byte, low bits first, with the top bit
//// set on every byte but the last.

import gleam/result

/// `packed` with `number` after it
pub fn put(packed: BitArray, number: Int) -> BitArray {
  case number < 128 {
    True -> <<packed:bits, number>>
    False -> put(<<packed:bits, { number % 128 + 128 }>>, number / 128)
  }
}

/// the number that `packed` starts with, and what comes after it
pub fn take(packed: BitArray) -> Result(#(Int, BitArray), Nil) {
  case packed {
    <<byte, rest:bits>> if byte < 128 -> Ok(#(byte, rest))
    <<byte, rest:bits>> -> {
      use #(high, rest) <- result.map(take(rest))
      #(byte - 128 + high * 128, rest)
    }
    _ -> Error(Nil)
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
