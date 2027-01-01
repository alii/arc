import arc/rt/utf8
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/string

// Halves of surrogate pairs that are by themselves stay as they are in both, see
// `js_string.wtf8`

// final sigma rule, which utf8.lowercase lacks
pub fn to_lower_case(s: String) -> String {
  use <- option.lazy_unwrap(utf8.ascii_lower(s))
  use s <- around_halves(s)
  case utf8.contains(s, "\u{03A3}", 0) {
    False -> utf8.lowercase(s)
    True -> {
      let cps =
        string.to_utf_codepoints(s) |> list.map(string.utf_codepoint_to_int)
      sigma_assemble(split_cps_on_sigma(cps, [], []), is_first: True)
    }
  }
}

pub fn to_upper_case(s: String) -> String {
  use <- option.lazy_unwrap(utf8.ascii_upper(s))
  around_halves(s, utf8.uppercase)
}

/// the text with each part that has no half by itself in it mapped
@external(erlang, "arc_rt_wtf8_ffi", "around_halves")
pub fn around_halves(s: String, map: fn(String) -> String) -> String

fn split_cps_on_sigma(
  cps: List(Int),
  cur: List(Int),
  acc: List(List(Int)),
) -> List(List(Int)) {
  case cps {
    [] -> list.reverse([list.reverse(cur), ..acc])
    [0x03A3, ..rest] -> split_cps_on_sigma(rest, [], [list.reverse(cur), ..acc])
    [cp, ..rest] -> split_cps_on_sigma(rest, [cp, ..cur], acc)
  }
}

fn sigma_assemble(parts: List(List(Int)), is_first is_first: Bool) -> String {
  case parts {
    [] -> ""
    [last] -> lowercase_cps(last)
    [part, ..rest] -> {
      let preceded = case first_non_ignorable_cased(list.reverse(part)) {
        Some(cased) -> cased
        None -> !is_first
      }
      let followed = case rest {
        [next, ..more] ->
          case first_non_ignorable_cased(next) {
            Some(cased) -> cased
            None -> more != []
          }
        [] -> False
      }
      let sigma = case preceded && !followed {
        True -> "\u{03C2}"
        False -> "\u{03C3}"
      }
      lowercase_cps(part) <> sigma <> sigma_assemble(rest, is_first: False)
    }
  }
}

fn lowercase_cps(cps: List(Int)) -> String {
  cps
  |> list.filter_map(string.utf_codepoint)
  |> string.from_utf_codepoints
  |> utf8.lowercase
}

fn first_non_ignorable_cased(cps: List(Int)) -> Option(Bool) {
  case cps {
    [] -> None
    [cp, ..rest] ->
      case is_case_ignorable_cp(cp) {
        True -> first_non_ignorable_cased(rest)
        False -> Some(is_cased_cp(cp))
      }
  }
}

fn is_cased_cp(cp: Int) -> Bool {
  case cp {
    _ if cp >= 0x41 && cp <= 0x5A -> True
    _ if cp >= 0x61 && cp <= 0x7A -> True
    0xAA | 0xB5 | 0xBA -> True
    _ if cp >= 0xC0 && cp <= 0xD6 -> True
    _ if cp >= 0xD8 && cp <= 0xF6 -> True
    _ if cp >= 0xF8 && cp <= 0x2AF -> True
    _ if cp >= 0x370 && cp <= 0x373 -> True
    0x376 | 0x377 | 0x37F | 0x386 -> True
    _ if cp >= 0x37B && cp <= 0x37D -> True
    _ if cp >= 0x388 && cp <= 0x481 -> True
    _ if cp >= 0x48A && cp <= 0x52F -> True
    _ if cp >= 0x531 && cp <= 0x556 -> True
    _ if cp >= 0x560 && cp <= 0x588 -> True
    _ if cp >= 0x10A0 && cp <= 0x10CD -> True
    _ if cp >= 0x13A0 && cp <= 0x13FD -> True
    _ if cp >= 0x1C80 && cp <= 0x1C88 -> True
    _ if cp >= 0x1C90 && cp <= 0x1CBF -> True
    _ if cp >= 0x1E00 && cp <= 0x1FFC -> True
    _ if cp >= 0x2126 && cp <= 0x212B -> True
    _ if cp >= 0x2160 && cp <= 0x217F -> True
    0x2183 | 0x2184 -> True
    _ if cp >= 0x24B6 && cp <= 0x24E9 -> True
    _ if cp >= 0x2C00 && cp <= 0x2D2D -> True
    _ if cp >= 0xA640 && cp <= 0xA66D -> True
    _ if cp >= 0xA680 && cp <= 0xA69B -> True
    _ if cp >= 0xA722 && cp <= 0xA787 -> True
    _ if cp >= 0xA78B && cp <= 0xA7CA -> True
    _ if cp >= 0xAB70 && cp <= 0xABBF -> True
    _ if cp >= 0xFB00 && cp <= 0xFB17 -> True
    _ if cp >= 0xFF21 && cp <= 0xFF3A -> True
    _ if cp >= 0xFF41 && cp <= 0xFF5A -> True
    _ if cp >= 0x10400 && cp <= 0x104FB -> True
    _ if cp >= 0x10C80 && cp <= 0x10CFF -> True
    _ if cp >= 0x118A0 && cp <= 0x118DF -> True
    _ if cp >= 0x16E40 && cp <= 0x16E7F -> True
    _ if cp >= 0x1D400 && cp <= 0x1D7CB -> True
    _ if cp >= 0x1E900 && cp <= 0x1E943 -> True
    _ -> False
  }
}

fn is_case_ignorable_cp(cp: Int) -> Bool {
  case cp {
    0x27
    | 0x2E
    | 0x3A
    | 0x5E
    | 0x60
    | 0xA8
    | 0xAD
    | 0xAF
    | 0xB4
    | 0xB7
    | 0xB8 -> True
    _ if cp >= 0x2B0 && cp <= 0x36F -> True
    0x374 | 0x375 | 0x37A | 0x384 | 0x385 | 0x387 -> True
    _ if cp >= 0x483 && cp <= 0x489 -> True
    _ if cp >= 0x559 && cp <= 0x55F -> True
    _ if cp >= 0x591 && cp <= 0x5C7 -> True
    0x5F3 | 0x5F4 -> True
    _ if cp >= 0x600 && cp <= 0x605 -> True
    _ if cp >= 0x610 && cp <= 0x61A -> True
    0x61C | 0x640 | 0x670 | 0x6DD | 0x70F | 0x711 -> True
    _ if cp >= 0x64B && cp <= 0x65F -> True
    _ if cp >= 0x6D6 && cp <= 0x6DC -> True
    _ if cp >= 0x6DF && cp <= 0x6E8 -> True
    _ if cp >= 0x6EA && cp <= 0x6ED -> True
    _ if cp >= 0x730 && cp <= 0x74A -> True
    _ if cp >= 0x7A6 && cp <= 0x7B0 -> True
    _ if cp >= 0x7EB && cp <= 0x7F5 -> True
    _ if cp >= 0x816 && cp <= 0x82D -> True
    _ if cp >= 0x180B && cp <= 0x180E -> True
    _ if cp >= 0x1AB0 && cp <= 0x1AFF -> True
    _ if cp >= 0x1C78 && cp <= 0x1C7D -> True
    _ if cp >= 0x1DC0 && cp <= 0x1DFF -> True
    0x1FBD -> True
    _ if cp >= 0x1FBF && cp <= 0x1FC1 -> True
    _ if cp >= 0x1FCD && cp <= 0x1FCF -> True
    _ if cp >= 0x1FDD && cp <= 0x1FDF -> True
    _ if cp >= 0x1FED && cp <= 0x1FEF -> True
    0x1FFD | 0x1FFE -> True
    0x2018 | 0x2019 | 0x2024 | 0x2027 -> True
    _ if cp >= 0x200B && cp <= 0x200F -> True
    _ if cp >= 0x202A && cp <= 0x202E -> True
    _ if cp >= 0x2060 && cp <= 0x2064 -> True
    _ if cp >= 0x2066 && cp <= 0x206F -> True
    0x2071 | 0x207F -> True
    _ if cp >= 0x2090 && cp <= 0x209C -> True
    _ if cp >= 0x20D0 && cp <= 0x20F0 -> True
    0x2C7C | 0x2C7D | 0x2D6F | 0x2D7F | 0x2E2F -> True
    _ if cp >= 0x2DE0 && cp <= 0x2DFF -> True
    0x3005 | 0x303B | 0x309B | 0x309C | 0xFB1E -> True
    _ if cp >= 0xA66F && cp <= 0xA672 -> True
    _ if cp >= 0xA674 && cp <= 0xA67D -> True
    0xA67F | 0xA69C | 0xA69D | 0xA69E | 0xA69F -> True
    _ if cp >= 0xA700 && cp <= 0xA721 -> True
    0xA770 | 0xA788 | 0xA789 | 0xA78A | 0xA7F8 | 0xA7F9 -> True
    _ if cp >= 0xFE00 && cp <= 0xFE0F -> True
    _ if cp >= 0xFE20 && cp <= 0xFE2F -> True
    0xFE13 | 0xFE52 | 0xFE55 | 0xFEFF | 0xFF07 | 0xFF0E | 0xFF1A -> True
    0xFF3E | 0xFF40 | 0xFF70 | 0xFF9E | 0xFF9F | 0xFFE3 -> True
    _ if cp >= 0x1D165 && cp <= 0x1D244 -> True
    _ if cp >= 0xE0001 && cp <= 0xE01EF -> True
    _ -> False
  }
}
