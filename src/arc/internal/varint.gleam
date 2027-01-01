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
