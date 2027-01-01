import arc/rt/builtins/intl_locale
import arc/rt/intl_data.{
  type CollatorState, CaseFirstFalse, CaseFirstUpper, CollatorState, SensAccent,
  SensBase, SensVariant, UsageSort,
}
import arc/rt/utf8
import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/order.{type Order}
import gleam/string

// ecma-402 §10.3.3 using a simplified root-locale uca
pub fn collator_compare(c: CollatorState, a: String, b: String) -> Int {
  case c {
    CollatorState(
      sensitivity: SensVariant,
      ignore_punctuation: False,
      numeric: False,
      case_first: CaseFirstFalse,
      ..,
    ) -> {
      use <- compare_plain(a, b)
      compare_with_options(c, a, b)
    }
    _ -> compare_with_options(c, a, b)
  }
}

/// what localeCompare answers for two texts alone
pub fn default_compare(a: String, b: String) -> Int {
  use <- compare_plain(a, b)
  compare_with_options(default_collator(), a, b)
}

// what no locales and no options make
fn default_collator() -> CollatorState {
  CollatorState(
    locale: intl_locale.default_locale(),
    usage: UsageSort,
    sensitivity: SensVariant,
    ignore_punctuation: False,
    collation: "default",
    numeric: False,
    case_first: CaseFirstFalse,
  )
}

/// the order with no options set, asking `otherwise` where accents play a part
@external(erlang, "arc_rt_collate_ffi", "compare")
fn compare_plain(a: String, b: String, otherwise: fn() -> Int) -> Int

fn compare_with_options(c: CollatorState, a: String, b: String) -> Int {
  use <- bool.guard(a == b, 0)
  let #(a, b) = case c.ignore_punctuation {
    True -> #(strip_punctuation(a), strip_punctuation(b))
    False -> #(a, b)
  }
  order.to_int(case utf8.ascii_lower(a), utf8.ascii_lower(b) {
    Some(lower_a), Some(lower_b) -> {
      use <- order.lazy_break_tie(compare_letters(c, lower_a, lower_b))
      compare_accents_and_case(c, a, b, lower_a, lower_b)
    }
    _, _ -> {
      let lower_a = utf8.lowercase(a)
      let lower_b = utf8.lowercase(b)
      use <- order.lazy_break_tie(compare_letters(
        c,
        base_letters(lower_a),
        base_letters(lower_b),
      ))
      let #(a, lower_a) = fold_combining(a, lower_a)
      let #(b, lower_b) = fold_combining(b, lower_b)
      compare_accents_and_case(c, a, b, lower_a, lower_b)
    }
  })
}

fn compare_letters(c: CollatorState, a: String, b: String) -> Order {
  case c.numeric {
    True -> numeric_compare(<<a:utf8>>, <<b:utf8>>)
    False -> string.compare(a, b)
  }
}

fn compare_accents_and_case(
  c: CollatorState,
  a: String,
  b: String,
  lower_a: String,
  lower_b: String,
) -> Order {
  let accents = string.compare(lower_a, lower_b)
  case c.sensitivity, accents, c.case_first {
    SensBase, _, _ -> order.Eq
    SensAccent, _, _ -> accents
    SensVariant, order.Lt, _ | SensVariant, order.Gt, _ -> accents
    _, _, CaseFirstUpper -> string.compare(a, b)
    // where only case differs the capital has the lower codepoint
    _, order.Eq, _ -> string.compare(b, a)
    _, _, _ -> string.compare(swap_case(a), swap_case(b))
  }
}

fn strip_punctuation(s: String) -> String {
  string.to_utf_codepoints(s)
  |> list.filter(fn(cp) {
    let c = string.utf_codepoint_to_int(cp)
    !{
      c == 0x20
      || { c >= 0x21 && c <= 0x2f }
      || { c >= 0x3a && c <= 0x40 }
      || { c >= 0x5b && c <= 0x60 }
      || { c >= 0x7b && c <= 0x7e }
    }
  })
  |> string.from_utf_codepoints
}

/// lowercase text without its accents
@external(erlang, "arc_rt_collate_ffi", "base_letters")
fn base_letters(text: String) -> String

// the text with its accents as part of their letters, and that in lowercase
fn fold_combining(s: String, lower: String) -> #(String, String) {
  // what begins U+0300 to U+033F
  use <- bool.guard(!utf8.has_byte(s, 0xcc), #(s, lower))
  let folded =
    string.to_graphemes(s)
    |> list.map(compose_grapheme)
    |> string.join("")
  #(folded, utf8.lowercase(folded))
}

fn compose_grapheme(g: String) -> String {
  case string.to_utf_codepoints(g) {
    [base, mark] ->
      precomposed(
        string.from_utf_codepoints([base]),
        string.utf_codepoint_to_int(mark),
      )
      |> option.unwrap(g)
    _ -> g
  }
}

fn precomposed(base: String, mark: Int) -> Option(String) {
  case base, mark {
    "a", 0x300 -> Some("à")
    "a", 0x301 -> Some("á")
    "a", 0x302 -> Some("â")
    "a", 0x303 -> Some("ã")
    "a", 0x308 -> Some("ä")
    "a", 0x30a -> Some("å")
    "e", 0x300 -> Some("è")
    "e", 0x301 -> Some("é")
    "e", 0x302 -> Some("ê")
    "e", 0x308 -> Some("ë")
    "i", 0x300 -> Some("ì")
    "i", 0x301 -> Some("í")
    "i", 0x302 -> Some("î")
    "i", 0x308 -> Some("ï")
    "o", 0x300 -> Some("ò")
    "o", 0x301 -> Some("ó")
    "o", 0x302 -> Some("ô")
    "o", 0x303 -> Some("õ")
    "o", 0x308 -> Some("ö")
    "u", 0x300 -> Some("ù")
    "u", 0x301 -> Some("ú")
    "u", 0x302 -> Some("û")
    "u", 0x308 -> Some("ü")
    "n", 0x303 -> Some("ñ")
    "c", 0x327 -> Some("ç")
    "y", 0x301 -> Some("ý")
    "y", 0x308 -> Some("ÿ")
    "A", 0x300 -> Some("À")
    "A", 0x301 -> Some("Á")
    "A", 0x302 -> Some("Â")
    "A", 0x303 -> Some("Ã")
    "A", 0x308 -> Some("Ä")
    "A", 0x30a -> Some("Å")
    "E", 0x301 -> Some("É")
    "I", 0x301 -> Some("Í")
    "O", 0x301 -> Some("Ó")
    "O", 0x303 -> Some("Õ")
    "O", 0x308 -> Some("Ö")
    "U", 0x301 -> Some("Ú")
    "U", 0x308 -> Some("Ü")
    "N", 0x303 -> Some("Ñ")
    "C", 0x327 -> Some("Ç")
    _, _ -> None
  }
}

fn swap_case(s: String) -> String {
  string.to_utf_codepoints(s)
  |> list.map(fn(cp) {
    let c = string.utf_codepoint_to_int(cp)
    let swapped = case c {
      _ if c >= 0x41 && c <= 0x5a -> c + 32
      _ if c >= 0x61 && c <= 0x7a -> c - 32
      _ -> c
    }
    case string.utf_codepoint(swapped) {
      Ok(v) -> v
      Error(Nil) -> cp
    }
  })
  |> string.from_utf_codepoints
}

// text with each run of digits compared by its value
fn numeric_compare(a: BitArray, b: BitArray) -> Order {
  case a, b {
    <<x, _:bits>>, <<y, _:bits>>
      if x >= 0x30 && x <= 0x39 && y >= 0x30 && y <= 0x39
    -> {
      let #(number_a, a) = take_number(a)
      let #(number_b, b) = take_number(b)
      use <- order.lazy_break_tie(int.compare(
        bit_array.byte_size(number_a),
        bit_array.byte_size(number_b),
      ))
      use <- order.lazy_break_tie(bit_array.compare(number_a, number_b))
      numeric_compare(a, b)
    }
    <<x, a:bits>>, <<y, b:bits>> if x == y -> numeric_compare(a, b)
    _, _ -> bit_array.compare(a, b)
  }
}

// the digits at the front from the first that isn't 0, and what follows them
fn take_number(text: BitArray) -> #(BitArray, BitArray) {
  case text {
    <<0x30, rest:bits>> -> take_number(rest)
    _ -> {
      let size = count_digits(text, 0)
      let assert <<number:bytes-size(size), rest:bits>> = text
      #(number, rest)
    }
  }
}

fn count_digits(text: BitArray, n: Int) -> Int {
  case text {
    <<c, rest:bits>> if c >= 0x30 && c <= 0x39 -> count_digits(rest, n + 1)
    _ -> n
  }
}
