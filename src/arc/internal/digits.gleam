import gleam/int
import gleam/option.{type Option, None, Some}
import gleam/string

// not int.base_parse, because that accepts a leading sign
pub fn hex_value_code(code: Int) -> Option(Int) {
  case code {
    _ if code >= 0x30 && code <= 0x39 -> Some(code - 0x30)
    _ if code >= 0x41 && code <= 0x46 -> Some(code - 0x41 + 10)
    _ if code >= 0x61 && code <= 0x66 -> Some(code - 0x61 + 10)
    _ -> None
  }
}

pub fn is_decimal_code(c: Int) -> Bool {
  c >= 0x30 && c <= 0x39
}

pub fn is_ascii_alpha_code(c: Int) -> Bool {
  { c >= 0x41 && c <= 0x5A } || { c >= 0x61 && c <= 0x7A }
}

pub fn is_ascii_alnum_code(c: Int) -> Bool {
  is_decimal_code(c) || is_ascii_alpha_code(c)
}

/// the digit that s begins with, and what follows it
pub fn first_digit(s: String) -> Option(#(Int, String)) {
  case s {
    "0" <> rest -> Some(#(0, rest))
    "1" <> rest -> Some(#(1, rest))
    "2" <> rest -> Some(#(2, rest))
    "3" <> rest -> Some(#(3, rest))
    "4" <> rest -> Some(#(4, rest))
    "5" <> rest -> Some(#(5, rest))
    "6" <> rest -> Some(#(6, rest))
    "7" <> rest -> Some(#(7, rest))
    "8" <> rest -> Some(#(8, rest))
    "9" <> rest -> Some(#(9, rest))
    _ -> None
  }
}

// exactly n digits, none if fewer
pub fn take(s: String, n: Int) -> Option(#(Int, String)) {
  take_loop(s, n, 0)
}

fn take_loop(s: String, n: Int, acc: Int) -> Option(#(Int, String)) {
  case n {
    0 -> Some(#(acc, s))
    _ ->
      case first_digit(s) {
        Some(#(d, rest)) -> take_loop(rest, n - 1, acc * 10 + d)
        None -> None
      }
  }
}

pub fn pad2(n: Int) -> String {
  int.to_string(int.absolute_value(n)) |> pad_zeros(2)
}

pub fn pad3(n: Int) -> String {
  int.to_string(int.absolute_value(n)) |> pad_zeros(3)
}

/// string.pad_start would look for graphemes, which digits have no need of
pub fn pad_zeros(digits: String, width: Int) -> String {
  case string.byte_size(digits) < width {
    True -> pad_zeros("0" <> digits, width)
    False -> digits
  }
}
