import arc/internal/bytes
import arc/internal/digits
import arc/internal/utf16
import arc/parser/lexer
import arc/parser/regex_error.{
  type PatternError, BackReferenceOutOfRange, BackslashAtEnd, DuplicateFlag,
  DuplicateGroupName, EmptyGroupName, EmptyModifiers, ExclusiveUnicodeFlags,
  InvalidClassCharacter, InvalidClassEscape, InvalidClassRange,
  InvalidClassSetOperation, InvalidDecimalEscape, InvalidEscape, InvalidFlag,
  InvalidGroupName, InvalidHexEscape, InvalidModifierFlags,
  InvalidNamedReference, InvalidPropertyName, InvalidUnicodeEscape,
  InvalidUnicodeEscapeValue, LoneClassBracket, LoneQuantifierBrackets,
  MissingClosingParen, NegatedClassOfStrings, NothingToRepeat,
  OutOfOrderClassRange, OutOfOrderQuantifier, PropertyOfStringsRequiresVFlag,
  RepeatedModifierFlag, ReservedDoublePunctuator, UnmatchedParen,
  UnterminatedClass, UnterminatedGroupName, UnterminatedRegex,
}
import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string

pub type RegexMode {
  Legacy
  Unicode
  UnicodeSets
}

pub type RegexFlags {
  RegexFlags(mode: RegexMode, text: String)
}

// returns the position just past the closing /
pub fn skip_body(bytes: BitArray, pos: Int) -> Result(Int, PatternError) {
  case bytes {
    <<_:bytes-size(pos), rest:bytes>> ->
      skip_body_loop(rest, pos, in_class: False)
    _ -> Error(UnterminatedRegex(pos))
  }
}

// line terminators end it, even escaped; trail bytes fall through
fn skip_body_loop(
  rest: BitArray,
  pos: Int,
  in_class in_class: Bool,
) -> Result(Int, PatternError) {
  case rest {
    <<0x5c, 0x0a, _:bytes>> | <<0x5c, 0x0d, _:bytes>> ->
      Error(UnterminatedRegex(pos + 1))
    <<0x5c, 0xe2, 0x80, 0xa8, _:bytes>> | <<0x5c, 0xe2, 0x80, 0xa9, _:bytes>> ->
      Error(UnterminatedRegex(pos + 1))
    <<0x5c, _, rest:bytes>> -> skip_body_loop(rest, pos + 2, in_class)
    <<0x5c, _:bytes>> -> Error(UnterminatedRegex(pos + 1))
    <<0x5b, rest:bytes>> -> skip_body_loop(rest, pos + 1, in_class: True)
    <<0x5d, rest:bytes>> -> skip_body_loop(rest, pos + 1, in_class: False)
    <<0x2f, _:bytes>> if !in_class -> Ok(pos + 1)
    <<0x0a, _:bytes>> | <<0x0d, _:bytes>> -> Error(UnterminatedRegex(pos))
    <<0xe2, 0x80, 0xa8, _:bytes>> | <<0xe2, 0x80, 0xa9, _:bytes>> ->
      Error(UnterminatedRegex(pos))
    <<_, rest:bytes>> -> skip_body_loop(rest, pos + 1, in_class)
    _ -> Error(UnterminatedRegex(pos))
  }
}

pub fn skip_flags(
  src: BitArray,
  pos: Int,
) -> Result(#(Int, RegexFlags), PatternError) {
  use #(end, seen) <- result.try(scan_regex_flags(src, pos, []))
  use mode <- result.map(mode_of_flags(seen, pos))
  #(end, RegexFlags(mode:, text: bytes.unsafe_slice(src, pos, end - pos)))
}

pub fn validate_flags(flags: String) -> Result(RegexFlags, PatternError) {
  let bytes = <<flags:utf8>>
  use #(end, seen) <- result.try(scan_regex_flags(bytes, 0, []))
  use Nil <- result.try(case end >= bit_array.byte_size(bytes) {
    True -> Ok(Nil)
    False -> Error(InvalidFlag(end, grapheme_at(bytes, end)))
  })
  use mode <- result.map(mode_of_flags(seen, 0))
  RegexFlags(mode:, text: flags)
}

/// valid flags in the order that `flags` gives them, which is that of the alphabet
pub fn ordered_flags(flags: String) -> String {
  case are_in_order(<<flags:utf8>>) {
    True -> flags
    False ->
      string.to_utf_codepoints(flags)
      |> list.sort(fn(a, b) {
        int.compare(
          string.utf_codepoint_to_int(a),
          string.utf_codepoint_to_int(b),
        )
      })
      |> string.from_utf_codepoints
  }
}

fn are_in_order(flags: BitArray) -> Bool {
  case flags {
    <<a, b, _:bits>> if a > b -> False
    <<_, rest:bits>> -> are_in_order(rest)
    _ -> True
  }
}

fn scan_regex_flags(
  src: BitArray,
  pos: Int,
  seen: List(String),
) -> Result(#(Int, List(String)), PatternError) {
  case bytes.ascii_at(src, pos) {
    Some("g" as ch)
    | Some("i" as ch)
    | Some("m" as ch)
    | Some("s" as ch)
    | Some("u" as ch)
    | Some("v" as ch)
    | Some("y" as ch)
    | Some("d" as ch) ->
      case list.contains(seen, ch) {
        True -> Error(DuplicateFlag(pos, ch))
        False -> scan_regex_flags(src, pos + 1, [ch, ..seen])
      }
    _ -> Ok(#(pos, seen))
  }
}

fn mode_of_flags(
  seen: List(String),
  pos: Int,
) -> Result(RegexMode, PatternError) {
  case list.contains(seen, "u"), list.contains(seen, "v") {
    True, True -> Error(ExclusiveUnicodeFlags(pos))
    True, False -> Ok(Unicode)
    False, True -> Ok(UnicodeSets)
    False, False -> Ok(Legacy)
  }
}

fn grapheme_at(bytes: BitArray, pos: Int) -> String {
  bit_array.slice(bytes, pos, bit_array.byte_size(bytes) - pos)
  |> result.try(bit_array.to_string)
  |> result.try(string.first)
  |> result.unwrap("")
}

type PatternContext {
  PatternContext(
    bytes: BitArray,
    end: Int,
    mode: RegexMode,
    capture_count: Int,
    group_names: List(String),
    has_named_groups: Bool,
  )
}

// §22.2.1.1 pattern early errors, annex b grammar without u/v
pub fn validate_pattern(
  bytes: BitArray,
  start: Int,
  end: Int,
  flags: RegexFlags,
) -> Result(Nil, PatternError) {
  let ctx =
    PatternContext(
      bytes:,
      end:,
      mode: flags.mode,
      capture_count: 0,
      group_names: [],
      has_named_groups: False,
    )
    |> scan_groups(
      byte_range(bytes, start, end),
      start,
      0,
      flags.mode == UnicodeSets,
    )
  use #(stop, _names) <- result.try(parse_disjunction(ctx, start))
  use <- bool.guard(stop < end, Error(UnmatchedParen(stop)))
  Ok(Nil)
}

fn byte_range(bytes: BitArray, start: Int, end: Int) -> BitArray {
  case bytes {
    <<_:bytes-size(start), range:bytes-size(end - start), _:bytes>> -> range
    _ -> <<>>
  }
}

fn rest_of_pattern(ctx: PatternContext, pos: Int) -> BitArray {
  byte_range(ctx.bytes, pos, ctx.end)
}

fn scan_groups(
  ctx: PatternContext,
  rest: BitArray,
  pos: Int,
  class_depth: Int,
  classes_nest: Bool,
) -> PatternContext {
  case rest, class_depth {
    <<"\\", _, rest:bytes>>, _ ->
      scan_groups(ctx, rest, pos + 2, class_depth, classes_nest)
    <<"[", rest:bytes>>, _ if classes_nest ->
      scan_groups(ctx, rest, pos + 1, class_depth + 1, classes_nest)
    <<"[", rest:bytes>>, _ -> scan_groups(ctx, rest, pos + 1, 1, classes_nest)
    <<"]", rest:bytes>>, _ if classes_nest ->
      scan_groups(ctx, rest, pos + 1, int.max(class_depth - 1, 0), classes_nest)
    <<"]", rest:bytes>>, _ -> scan_groups(ctx, rest, pos + 1, 0, classes_nest)
    <<"(?<=", rest:bytes>>, 0 | <<"(?<!", rest:bytes>>, 0 ->
      scan_groups(ctx, rest, pos + 4, 0, classes_nest)
    <<"(?<", rest:bytes>>, 0 -> {
      let group_names = case parse_group_name(ctx, pos + 3) {
        Ok(#(name, _)) -> [name, ..ctx.group_names]
        Error(_malformed_name) -> ctx.group_names
      }
      let ctx =
        PatternContext(
          ..ctx,
          capture_count: ctx.capture_count + 1,
          group_names:,
          has_named_groups: True,
        )
      scan_groups(ctx, rest, pos + 3, 0, classes_nest)
    }
    <<"(?", rest:bytes>>, 0 -> scan_groups(ctx, rest, pos + 2, 0, classes_nest)
    <<"(", rest:bytes>>, 0 -> {
      let ctx = PatternContext(..ctx, capture_count: ctx.capture_count + 1)
      scan_groups(ctx, rest, pos + 1, 0, classes_nest)
    }
    <<_, rest:bytes>>, _ ->
      scan_groups(ctx, rest, pos + 1, class_depth, classes_nest)
    _, _ -> ctx
  }
}

type CodePoint {
  CodePoint(value: Int, width: Int)
}

fn codepoint_at(ctx: PatternContext, pos: Int) -> Option(CodePoint) {
  case rest_of_pattern(ctx, pos) {
    <<b, _:bytes>> if b < 0x80 -> Some(CodePoint(b, 1))
    <<c:utf8_codepoint, _:bytes>> -> {
      let value = string.utf_codepoint_to_int(c)
      Some(CodePoint(value, codepoint_width(value)))
    }
    // half of a surrogate pair by itself
    <<0xED, 2:2, high:6, 2:2, low:6, _:bytes>> ->
      Some(CodePoint(0xD000 + high * 64 + low, 3))
    <<b, _:bytes>> -> Some(CodePoint(b, 1))
    _ -> None
  }
}

fn codepoint_width(cp: Int) -> Int {
  case cp {
    c if c >= 0x10000 -> 4
    c if c >= 0x800 -> 3
    c if c >= 0x80 -> 2
    _ -> 1
  }
}

fn char_width_at(ctx: PatternContext, pos: Int) -> Int {
  use <- bool.guard(byte_at(ctx, pos) < 0x80, 1)
  case codepoint_at(ctx, pos) {
    Some(CodePoint(width:, ..)) -> width
    None -> 1
  }
}

// the char after a backslash, split the way the escape tables need it
type EscapedChar {
  Digit(value: Int)
  Ascii(char: String)
  NonAscii(value: Int, width: Int)
  EndOfPattern
}

fn escaped_char_at(ctx: PatternContext, pos: Int) -> EscapedChar {
  case codepoint_at(ctx, pos) {
    None -> EndOfPattern
    Some(CodePoint(value:, width:)) if value >= 0x80 -> NonAscii(value:, width:)
    Some(CodePoint(value:, ..)) if value >= 0x30 && value <= 0x39 ->
      Digit(value - 0x30)
    Some(_) -> Ascii(bytes.unsafe_slice(ctx.bytes, pos, 1))
  }
}

fn ascii_at(ctx: PatternContext, pos: Int) -> Option(String) {
  case pos < ctx.end {
    True -> bytes.ascii_at(ctx.bytes, pos)
    False -> None
  }
}

fn byte_at(ctx: PatternContext, pos: Int) -> Int {
  case pos < ctx.end {
    True -> bytes.byte_at(ctx.bytes, pos)
    False -> -1
  }
}

fn hex_at(ctx: PatternContext, pos: Int) -> Option(Int) {
  digits.hex_value_code(byte_at(ctx, pos))
}

fn hex4_at(ctx: PatternContext, pos: Int) -> Option(Int) {
  case
    hex_at(ctx, pos),
    hex_at(ctx, pos + 1),
    hex_at(ctx, pos + 2),
    hex_at(ctx, pos + 3)
  {
    Some(a), Some(b), Some(c), Some(d) ->
      Some({ { { a * 16 + b } * 16 + c } * 16 } + d)
    _, _, _, _ -> None
  }
}

fn digit_at(ctx: PatternContext, pos: Int) -> Option(Int) {
  case byte_at(ctx, pos) {
    b if b >= 0x30 && b <= 0x39 -> Some(b - 0x30)
    _ -> None
  }
}

fn octal_at(ctx: PatternContext, pos: Int) -> Option(Int) {
  case byte_at(ctx, pos) {
    b if b >= 0x30 && b <= 0x37 -> Some(b - 0x30)
    _ -> None
  }
}

fn ascii_code(ch: String) -> Int {
  case string.to_utf_codepoints(ch) {
    [cp, ..] -> string.utf_codepoint_to_int(cp)
    [] -> 0
  }
}

fn is_ascii_letter(ch: String) -> Bool {
  digits.is_ascii_alpha_code(ascii_code(ch))
}

fn decimal_run(ctx: PatternContext, pos: Int) -> #(Int, Option(Int)) {
  case rest_of_pattern(ctx, pos) {
    <<b, rest:bytes>> if b >= 0x30 && b <= 0x39 ->
      decimal_run_loop(rest, pos + 1, b - 0x30)
    _ -> #(pos, None)
  }
}

fn decimal_run_loop(rest: BitArray, pos: Int, acc: Int) -> #(Int, Option(Int)) {
  case rest {
    <<b, rest:bytes>> if b >= 0x30 && b <= 0x39 ->
      decimal_run_loop(rest, pos + 1, acc * 10 + b - 0x30)
    _ -> #(pos, Some(acc))
  }
}

fn hex_run(ctx: PatternContext, pos: Int) -> #(Int, Option(Int)) {
  case digits.hex_value_code(byte_at(ctx, pos)) {
    Some(d) -> hex_run_loop(rest_of_pattern(ctx, pos + 1), pos + 1, d)
    None -> #(pos, None)
  }
}

// value saturates past 0x10ffff, callers only range check it
fn hex_run_loop(rest: BitArray, pos: Int, acc: Int) -> #(Int, Option(Int)) {
  case rest {
    <<b, rest:bytes>> ->
      case digits.hex_value_code(b) {
        Some(_) if acc > 0x10ffff -> hex_run_loop(rest, pos + 1, acc)
        Some(d) -> hex_run_loop(rest, pos + 1, acc * 16 + d)
        None -> #(pos, Some(acc))
      }
    _ -> #(pos, Some(acc))
  }
}

type TermKind {
  AtomTerm
  AssertionTerm
  LookaheadTerm
}

fn parse_disjunction(
  ctx: PatternContext,
  pos: Int,
) -> Result(#(Int, List(String)), PatternError) {
  use #(pos2, names) <- result.try(parse_alternative(ctx, pos, []))
  case ascii_at(ctx, pos2) {
    Some("|") -> {
      use #(pos3, names2) <- result.map(parse_disjunction(ctx, pos2 + 1))
      #(pos3, list.append(names, names2))
    }
    _ -> Ok(#(pos2, names))
  }
}

fn parse_alternative(
  ctx: PatternContext,
  pos: Int,
  acc: List(String),
) -> Result(#(Int, List(String)), PatternError) {
  case byte_at(ctx, pos) {
    -1 | 0x7C | 0x29 -> Ok(#(pos, acc))
    _ ->
      case skip_plain(ctx, pos) {
        after if after > pos -> {
          use #(after, _quantified) <- result.try(parse_quantifier(ctx, after))
          parse_alternative(ctx, after, acc)
        }
        _ -> {
          use #(after, names) <- result.try(parse_quantified(ctx, pos, acc))
          parse_alternative(ctx, after, names)
        }
      }
  }
}

fn parse_quantified(
  ctx: PatternContext,
  pos: Int,
  seen: List(String),
) -> Result(#(Int, List(String)), PatternError) {
  use ParsedTerm(pos2, term_names, kind) <- result.try(parse_term(ctx, pos))
  use Nil <- result.try(check_no_duplicate(term_names, seen, pos))
  use #(pos3, quantified) <- result.try(parse_quantifier(ctx, pos2))
  case quantified, kind, ctx.mode {
    False, _, _ | True, AtomTerm, _ | True, LookaheadTerm, Legacy ->
      Ok(#(pos3, list.append(term_names, seen)))
    True, _, _ -> Error(NothingToRepeat(pos2))
  }
}

// past the characters that only stand for themselves in any mode
fn skip_plain(ctx: PatternContext, pos: Int) -> Int {
  case is_plain(byte_at(ctx, pos)) {
    True -> skip_plain(ctx, pos + 1)
    False -> pos
  }
}

fn is_plain(byte: Int) -> Bool {
  case byte {
    b if b >= 0x61 && b <= 0x7A -> True
    b if b >= 0x41 && b <= 0x5A -> True
    b if b >= 0x30 && b <= 0x39 -> True
    0x20 | 0x2D | 0x5F -> True
    _ -> False
  }
}

fn check_no_duplicate(
  new_names: List(String),
  seen: List(String),
  pos: Int,
) -> Result(Nil, PatternError) {
  case list.any(new_names, list.contains(seen, _)) {
    True -> Error(DuplicateGroupName(pos))
    False -> Ok(Nil)
  }
}

type ParsedTerm {
  ParsedTerm(after: Int, group_names: List(String), kind: TermKind)
}

fn parse_term(
  ctx: PatternContext,
  pos: Int,
) -> Result(ParsedTerm, PatternError) {
  let strict = ctx.mode != Legacy
  case ascii_at(ctx, pos) {
    Some("^") | Some("$") -> Ok(ParsedTerm(pos + 1, [], AssertionTerm))
    Some("\\") ->
      case ascii_at(ctx, pos + 1) {
        Some("b") | Some("B") -> Ok(ParsedTerm(pos + 2, [], AssertionTerm))
        _ -> {
          use pos2 <- result.map(parse_atom_escape(ctx, pos))
          ParsedTerm(pos2, [], AtomTerm)
        }
      }
    Some("(") -> parse_group(ctx, pos)
    Some("[") -> {
      use class <- result.map(parse_class(ctx, pos + 1))
      ParsedTerm(class.after, [], AtomTerm)
    }
    Some("*") | Some("+") | Some("?") -> Error(NothingToRepeat(pos))
    Some("{") if strict -> Error(LoneQuantifierBrackets(pos))
    Some("{") ->
      case braced_quantifier(ctx, pos) {
        Some(_) -> Error(NothingToRepeat(pos))
        None -> Ok(ParsedTerm(pos + 1, [], AtomTerm))
      }
    Some("}") if strict -> Error(LoneQuantifierBrackets(pos))
    Some("]") if strict -> Error(LoneClassBracket(pos))
    _ -> Ok(ParsedTerm(pos + char_width_at(ctx, pos), [], AtomTerm))
  }
}

fn parse_group(
  ctx: PatternContext,
  pos: Int,
) -> Result(ParsedTerm, PatternError) {
  case ascii_at(ctx, pos + 1), ascii_at(ctx, pos + 2), ascii_at(ctx, pos + 3) {
    Some("?"), Some("="), _ | Some("?"), Some("!"), _ ->
      group_rest(ctx, pos + 3, LookaheadTerm)
    Some("?"), Some(":"), _ -> group_rest(ctx, pos + 3, AtomTerm)
    Some("?"), Some("<"), Some("=") | Some("?"), Some("<"), Some("!") ->
      group_rest(ctx, pos + 4, AssertionTerm)
    Some("?"), Some("<"), _ -> {
      use #(name, after_name) <- result.try(parse_group_name(ctx, pos + 3))
      use #(pos2, inner) <- result.try(parse_group_body(ctx, after_name))
      use Nil <- result.try(check_no_duplicate([name], inner, pos))
      Ok(ParsedTerm(pos2, [name, ..inner], AtomTerm))
    }
    Some("?"), _, _ -> {
      use after_colon <- result.try(parse_modifiers(ctx, pos + 2))
      group_rest(ctx, after_colon, AtomTerm)
    }
    _, _, _ -> group_rest(ctx, pos + 1, AtomTerm)
  }
}

fn group_rest(
  ctx: PatternContext,
  pos: Int,
  kind: TermKind,
) -> Result(ParsedTerm, PatternError) {
  use #(pos2, names) <- result.map(parse_group_body(ctx, pos))
  ParsedTerm(pos2, names, kind)
}

fn parse_group_body(
  ctx: PatternContext,
  pos: Int,
) -> Result(#(Int, List(String)), PatternError) {
  use #(pos2, names) <- result.try(parse_disjunction(ctx, pos))
  case ascii_at(ctx, pos2) {
    Some(")") -> Ok(#(pos2 + 1, names))
    _ -> Error(MissingClosingParen(pos2))
  }
}

// pos is never ":" here, parse_group handles (?: itself
fn parse_modifiers(ctx: PatternContext, pos: Int) -> Result(Int, PatternError) {
  use #(pos2, add) <- result.try(parse_modifier_flags(ctx, pos, []))
  case ascii_at(ctx, pos2) {
    Some(":") -> Ok(pos2 + 1)
    Some("-") -> {
      use #(pos3, remove) <- result.try(parse_modifier_flags(ctx, pos2 + 1, []))
      use Nil <- result.try(case ascii_at(ctx, pos3) {
        Some(":") -> Ok(Nil)
        _ -> Error(InvalidModifierFlags(pos3))
      })
      use Nil <- result.try(case add, remove {
        [], [] -> Error(EmptyModifiers(pos))
        _, _ -> Ok(Nil)
      })
      case list.any(add, list.contains(remove, _)) {
        True -> Error(RepeatedModifierFlag(pos))
        False -> Ok(pos3 + 1)
      }
    }
    _ -> Error(InvalidModifierFlags(pos2))
  }
}

fn parse_modifier_flags(
  ctx: PatternContext,
  pos: Int,
  seen: List(String),
) -> Result(#(Int, List(String)), PatternError) {
  case ascii_at(ctx, pos) {
    Some("i" as f) | Some("m" as f) | Some("s" as f) ->
      case list.contains(seen, f) {
        True -> Error(RepeatedModifierFlag(pos))
        False -> parse_modifier_flags(ctx, pos + 1, [f, ..seen])
      }
    _ -> Ok(#(pos, seen))
  }
}

fn parse_quantifier(
  ctx: PatternContext,
  pos: Int,
) -> Result(#(Int, Bool), PatternError) {
  case ascii_at(ctx, pos) {
    Some("*") | Some("+") | Some("?") -> Ok(#(skip_lazy(ctx, pos + 1), True))
    Some("{") ->
      case braced_quantifier(ctx, pos), ctx.mode {
        Some(BracedQuantifier(min:, max: Some(max), ..)), _ if max < min ->
          Error(OutOfOrderQuantifier(pos))
        Some(BracedQuantifier(after:, ..)), _ ->
          Ok(#(skip_lazy(ctx, after), True))
        None, Legacy -> Ok(#(pos, False))
        None, Unicode | None, UnicodeSets -> Error(LoneQuantifierBrackets(pos))
      }
    _ -> Ok(#(pos, False))
  }
}

fn skip_lazy(ctx: PatternContext, pos: Int) -> Int {
  case ascii_at(ctx, pos) {
    Some("?") -> pos + 1
    _ -> pos
  }
}

type BracedQuantifier {
  BracedQuantifier(after: Int, min: Int, max: Option(Int))
}

fn braced_quantifier(
  ctx: PatternContext,
  pos: Int,
) -> Option(BracedQuantifier) {
  case decimal_run(ctx, pos + 1) {
    #(_, None) -> None
    #(min_end, Some(min)) ->
      case ascii_at(ctx, min_end) {
        Some("}") -> Some(BracedQuantifier(after: min_end + 1, min:, max: None))
        Some(",") -> {
          let #(max_end, max) = decimal_run(ctx, min_end + 1)
          case ascii_at(ctx, max_end) {
            Some("}") -> Some(BracedQuantifier(after: max_end + 1, min:, max:))
            _ -> None
          }
        }
        _ -> None
      }
  }
}

fn parse_atom_escape(
  ctx: PatternContext,
  pos: Int,
) -> Result(Int, PatternError) {
  let strict = ctx.mode != Legacy
  case escaped_char_at(ctx, pos + 1) {
    Digit(0) ->
      case strict && option.is_some(digit_at(ctx, pos + 2)) {
        True -> Error(InvalidDecimalEscape(pos))
        False -> Ok(pos + 2)
      }
    // back reference, annex b lets it run past the group count
    Digit(_) -> {
      let #(after, n) = decimal_run(ctx, pos + 1)
      case strict, n {
        True, Some(n) if n > ctx.capture_count ->
          Error(BackReferenceOutOfRange(pos))
        _, _ -> Ok(after)
      }
    }
    Ascii("k") ->
      case strict || ctx.has_named_groups, ascii_at(ctx, pos + 2) {
        False, _ -> Ok(pos + 2)
        True, Some("<") -> {
          use #(name, after) <- result.try(parse_group_name(ctx, pos + 3))
          case list.contains(ctx.group_names, name) {
            True -> Ok(after)
            False -> Error(InvalidNamedReference(pos))
          }
        }
        True, _ -> Error(InvalidNamedReference(pos))
      }
    _ -> {
      use atom <- result.map(parse_character_escape(ctx, pos, in_class: False))
      atom.after
    }
  }
}

type ClassAtom {
  ClassCharacter(after: Int, value: Int)
  // strings is whether it may have one that isn't a character, as some do with v
  CharacterClassEscape(after: Int, strings: Bool)
}

// escapes read the same in and out of a class, as in quickjs get_class_atom
fn parse_character_escape(
  ctx: PatternContext,
  pos: Int,
  in_class in_class: Bool,
) -> Result(ClassAtom, PatternError) {
  let strict = ctx.mode != Legacy
  let invalid = case in_class {
    True -> InvalidClassEscape(pos)
    False -> InvalidEscape(pos)
  }
  let char = fn(after, value) { Ok(ClassCharacter(after:, value:)) }
  case escaped_char_at(ctx, pos + 1) {
    EndOfPattern if in_class -> Error(UnterminatedClass(pos))
    EndOfPattern -> Error(BackslashAtEnd(pos))
    NonAscii(..) if strict -> Error(invalid)
    NonAscii(value:, width:) -> char(pos + 1 + width, value)
    Ascii("d")
    | Ascii("D")
    | Ascii("s")
    | Ascii("S")
    | Ascii("w")
    | Ascii("W") -> Ok(CharacterClassEscape(after: pos + 2, strings: False))
    Ascii("p" as ch) | Ascii("P" as ch) ->
      case ctx.mode {
        Legacy -> char(pos + 2, ascii_code(ch))
        Unicode | UnicodeSets -> {
          let allow_strings = ctx.mode == UnicodeSets && ch == "p"
          property_escape(ctx, pos, allow_strings:)
        }
      }
    Ascii("f") -> char(pos + 2, 0x0C)
    Ascii("n") -> char(pos + 2, 0x0A)
    Ascii("r") -> char(pos + 2, 0x0D)
    Ascii("t") -> char(pos + 2, 0x09)
    Ascii("v") -> char(pos + 2, 0x0B)
    // annex b lets \c take a digit or _ inside a class
    Ascii("c") -> {
      let annex_b_class = in_class && !strict
      case control_letter_at(ctx, pos + 2, annex_b_class), strict {
        Some(value), _ -> char(pos + 3, value)
        None, True -> Error(invalid)
        None, False -> char(pos + 1, 0x5C)
      }
    }
    Ascii("x") ->
      case hex_at(ctx, pos + 2), hex_at(ctx, pos + 3), strict {
        Some(h1), Some(h2), _ -> char(pos + 4, h1 * 16 + h2)
        _, _, True -> Error(InvalidHexEscape(pos))
        _, _, False -> char(pos + 2, 0x78)
      }
    Ascii("u") -> {
      use Escaped(after:, value:) <- result.map(parse_unicode_escape(ctx, pos))
      ClassCharacter(after:, value:)
    }
    // u/v allow only \0, annex b reads legacy octal
    Digit(d) ->
      case strict, d, digit_at(ctx, pos + 2) {
        False, _, _ -> Ok(legacy_octal_escape(ctx, pos, d))
        True, 0, None -> char(pos + 2, 0x00)
        True, _, _ -> Error(invalid)
      }
    Ascii("k") ->
      case strict || ctx.has_named_groups {
        True -> Error(invalid)
        False -> char(pos + 2, 0x6B)
      }
    // identity escape, u/v only allow syntax chars and /
    Ascii(other) ->
      case strict && !is_syntax_char(other) && other != "/" {
        True -> Error(invalid)
        False -> char(pos + 2, ascii_code(other))
      }
  }
}

fn control_letter_at(
  ctx: PatternContext,
  pos: Int,
  annex_b_class annex_b_class: Bool,
) -> Option(Int) {
  use ch <- option.then(ascii_at(ctx, pos))
  let accepted =
    is_ascii_letter(ch)
    || { annex_b_class && { option.is_some(digit_at(ctx, pos)) || ch == "_" } }
  case accepted {
    True -> Some(ascii_code(ch) % 32)
    False -> None
  }
}

fn legacy_octal_escape(
  ctx: PatternContext,
  pos: Int,
  first_digit: Int,
) -> ClassAtom {
  case first_digit {
    8 | 9 -> ClassCharacter(after: pos + 2, value: 0x30 + first_digit)
    _ -> {
      let max_more = case first_digit <= 3 {
        True -> 2
        False -> 1
      }
      let Escaped(after:, value:) =
        octal_run(ctx, pos + 2, max_more, first_digit)
      ClassCharacter(after:, value:)
    }
  }
}

fn octal_run(
  ctx: PatternContext,
  pos: Int,
  remaining: Int,
  acc: Int,
) -> Escaped {
  case remaining > 0, octal_at(ctx, pos) {
    True, Some(d) -> octal_run(ctx, pos + 1, remaining - 1, acc * 8 + d)
    _, _ -> Escaped(after: pos, value: acc)
  }
}

// an escape's code point and the position after it
type Escaped {
  Escaped(after: Int, value: Int)
}

// pattern \u, surrogate pairs only join under u or v
fn parse_unicode_escape(
  ctx: PatternContext,
  pos: Int,
) -> Result(Escaped, PatternError) {
  case hex4_at(ctx, pos + 2), ctx.mode {
    Some(code), Legacy -> Ok(Escaped(pos + 6, code))
    Some(code), Unicode | Some(code), UnicodeSets ->
      Ok(
        join_trailing_surrogate(Escaped(pos + 6, code), hex4_unicode_escape(
          ctx,
          _,
        )),
      )
    None, Legacy -> Ok(Escaped(pos + 2, 0x75))
    None, Unicode | None, UnicodeSets ->
      case braced_unicode_escape(ctx, pos) {
        Ok(escape) -> Ok(escape)
        Error(CodePointOutOfRange) -> Error(InvalidUnicodeEscapeValue(pos))
        Error(MalformedUnicodeEscape) -> Error(InvalidUnicodeEscape(pos))
      }
  }
}

type UnicodeEscapeError {
  MalformedUnicodeEscape
  CodePointOutOfRange
}

// \u{X..} with pos at the backslash
fn braced_unicode_escape(
  ctx: PatternContext,
  pos: Int,
) -> Result(Escaped, UnicodeEscapeError) {
  use <- bool.guard(
    ascii_at(ctx, pos + 2) != Some("{"),
    Error(MalformedUnicodeEscape),
  )
  let #(digits_end, value) = hex_run(ctx, pos + 3)
  case value, ascii_at(ctx, digits_end) {
    Some(v), Some("}") if v > 0x10FFFF -> Error(CodePointOutOfRange)
    Some(v), Some("}") -> Ok(Escaped(digits_end + 1, v))
    _, _ -> Error(MalformedUnicodeEscape)
  }
}

// \uXXXX with pos at the backslash
fn hex4_unicode_escape(ctx: PatternContext, pos: Int) -> Option(Escaped) {
  case ascii_at(ctx, pos), ascii_at(ctx, pos + 1), hex4_at(ctx, pos + 2) {
    Some("\\"), Some("u"), Some(code) -> Some(Escaped(pos + 6, code))
    _, _, _ -> None
  }
}

fn join_trailing_surrogate(
  lead_escape: Escaped,
  parse_trail: fn(Int) -> Option(Escaped),
) -> Escaped {
  let Escaped(after_lead, lead) = lead_escape
  use <- bool.guard(!utf16.is_high(lead), lead_escape)
  case parse_trail(after_lead) {
    Some(Escaped(after_trail, trail)) ->
      case utf16.is_low(trail) {
        True -> Escaped(after_trail, utf16.combine(lead, trail))
        False -> lead_escape
      }
    None -> lead_escape
  }
}

fn parse_class(
  ctx: PatternContext,
  pos: Int,
) -> Result(ClassAtom, PatternError) {
  let negated = ascii_at(ctx, pos) == Some("^")
  let body_start = case negated {
    True -> pos + 1
    False -> pos
  }
  case ctx.mode {
    UnicodeSets ->
      case parse_class_set(ctx, body_start, before: EmptySet, strings: False) {
        Ok(CharacterClassEscape(strings: True, ..)) if negated ->
          Error(NegatedClassOfStrings(pos))
        class -> class
      }
    Legacy | Unicode -> {
      use after <- result.map(parse_class_ranges(ctx, body_start))
      CharacterClassEscape(after:, strings: False)
    }
  }
}

fn parse_class_ranges(
  ctx: PatternContext,
  pos: Int,
) -> Result(Int, PatternError) {
  use <- bool.guard(pos >= ctx.end, Error(UnterminatedClass(pos)))
  use <- bool.guard(ascii_at(ctx, pos) == Some("]"), Ok(pos + 1))
  use low <- result.try(parse_class_atom(ctx, pos))
  let is_range =
    ascii_at(ctx, low.after) == Some("-")
    && low.after + 1 < ctx.end
    && ascii_at(ctx, low.after + 1) != Some("]")
  case is_range {
    True -> {
      use high <- result.try(parse_class_atom(ctx, low.after + 1))
      use Nil <- result.try(check_range(ctx, low, high, pos))
      parse_class_ranges(ctx, high.after)
    }
    False -> parse_class_ranges(ctx, low.after)
  }
}

fn check_range(
  ctx: PatternContext,
  low: ClassAtom,
  high: ClassAtom,
  pos: Int,
) -> Result(Nil, PatternError) {
  case low, high, ctx.mode {
    // without u a non-bmp endpoint is a surrogate pair, whose nearest half is the end
    ClassCharacter(value: low_value, ..),
      ClassCharacter(value: high_value, ..),
      Legacy
      if low_value > 0xFFFF || high_value > 0xFFFF
    ->
      case last_unit(low_value) > first_unit(high_value) {
        True -> Error(OutOfOrderClassRange(pos))
        False -> Ok(Nil)
      }
    ClassCharacter(value: low_value, ..),
      ClassCharacter(value: high_value, ..),
      _
      if low_value > high_value
    -> Error(OutOfOrderClassRange(pos))
    ClassCharacter(..), ClassCharacter(..), _ -> Ok(Nil)
    _, _, Legacy -> Ok(Nil)
    _, _, Unicode | _, _, UnicodeSets -> Error(InvalidClassRange(pos))
  }
}

fn first_unit(codepoint: Int) -> Int {
  case codepoint > 0xFFFF {
    True -> utf16.high(codepoint)
    False -> codepoint
  }
}

fn last_unit(codepoint: Int) -> Int {
  case codepoint > 0xFFFF {
    True -> utf16.low(codepoint)
    False -> codepoint
  }
}

fn parse_class_atom(
  ctx: PatternContext,
  pos: Int,
) -> Result(ClassAtom, PatternError) {
  case byte_at(ctx, pos) {
    0x5C -> parse_class_escape(ctx, pos)
    byte if byte >= 0 && byte < 0x80 ->
      Ok(ClassCharacter(after: pos + 1, value: byte))
    _ ->
      case codepoint_at(ctx, pos) {
        None -> Error(UnterminatedClass(pos))
        Some(CodePoint(value:, width:)) ->
          Ok(ClassCharacter(after: pos + width, value:))
      }
  }
}

fn parse_class_escape(
  ctx: PatternContext,
  pos: Int,
) -> Result(ClassAtom, PatternError) {
  case ascii_at(ctx, pos + 1) {
    Some("b") -> Ok(ClassCharacter(after: pos + 2, value: 0x08))
    Some("-") -> Ok(ClassCharacter(after: pos + 2, value: 0x2D))
    _ -> parse_character_escape(ctx, pos, in_class: True)
  }
}

type ClassSet {
  EmptySet
  // one operand, which an operator can follow
  Single(ClassAtom)
  // the last of several
  Several(ClassAtom)
  // the operands of an operator, which has to come before each further one
  Operation(operator: String)
}

fn parse_class_set(
  ctx: PatternContext,
  pos: Int,
  before set: ClassSet,
  strings strings: Bool,
) -> Result(ClassAtom, PatternError) {
  let next = ascii_at(ctx, pos + 1)
  case ascii_at(ctx, pos), set {
    Some("]"), _ -> Ok(CharacterClassEscape(after: pos + 1, strings:))
    Some("&" as ch), _ | Some("-" as ch), _ if next == Some(ch) -> {
      let goes_on = case set {
        Single(_) -> True
        Operation(operator) -> operator == ch
        EmptySet | Several(_) -> False
      }
      let three = ch == "&" && ascii_at(ctx, pos + 2) == Some("&")
      use <- bool.guard(!goes_on || three, Error(InvalidClassSetOperation(pos)))
      use atom <- result.try(parse_class_set_atom(ctx, pos + 2))
      let strings = strings && { ch == "-" || has_strings(atom) }
      parse_class_set(ctx, atom.after, before: Operation(ch), strings:)
    }
    Some("-"), Single(low) | Some("-"), Several(low) -> {
      use high <- result.try(parse_class_set_atom(ctx, pos + 1))
      use Nil <- result.try(check_range(ctx, low, high, pos))
      let range = CharacterClassEscape(after: high.after, strings: False)
      parse_class_set(ctx, high.after, before: Several(range), strings:)
    }
    _, Operation(_) if pos < ctx.end -> Error(InvalidClassSetOperation(pos))
    _, _ -> {
      use atom <- result.try(parse_class_set_atom(ctx, pos))
      let set = case set {
        EmptySet -> Single(atom)
        Single(_) | Several(_) | Operation(_) -> Several(atom)
      }
      let strings = strings || has_strings(atom)
      parse_class_set(ctx, atom.after, before: set, strings:)
    }
  }
}

fn has_strings(atom: ClassAtom) -> Bool {
  case atom {
    CharacterClassEscape(strings:, ..) -> strings
    ClassCharacter(..) -> False
  }
}

fn parse_class_set_atom(
  ctx: PatternContext,
  pos: Int,
) -> Result(ClassAtom, PatternError) {
  let next = ascii_at(ctx, pos + 1)
  case ascii_at(ctx, pos) {
    Some("[") -> parse_class(ctx, pos + 1)
    Some("\\") ->
      case next {
        Some("q") ->
          case ascii_at(ctx, pos + 2) {
            Some("{") -> parse_class_strings(ctx, pos + 3, 0, strings: False)
            _ -> Error(InvalidClassEscape(pos))
          }
        Some(ch) ->
          case is_class_set_escape(ch) {
            True -> Ok(ClassCharacter(after: pos + 2, value: ascii_code(ch)))
            False -> parse_class_escape(ctx, pos)
          }
        None -> parse_class_escape(ctx, pos)
      }
    Some(ch) ->
      case is_class_set_syntax_char(ch) {
        True -> Error(InvalidClassCharacter(pos))
        False ->
          case is_class_set_reserved_punctuator(ch) && next == Some(ch) {
            True -> Error(ReservedDoublePunctuator(pos))
            False -> parse_class_atom(ctx, pos)
          }
      }
    None -> parse_class_atom(ctx, pos)
  }
}

// what a \q{ has, where length is how long the alternative at pos is up to there
fn parse_class_strings(
  ctx: PatternContext,
  pos: Int,
  length: Int,
  strings strings: Bool,
) -> Result(ClassAtom, PatternError) {
  let strings_by_now = strings || length != 1
  case ascii_at(ctx, pos) {
    Some("}") ->
      Ok(CharacterClassEscape(after: pos + 1, strings: strings_by_now))
    Some("|") -> parse_class_strings(ctx, pos + 1, 0, strings: strings_by_now)
    _ ->
      case parse_class_set_atom(ctx, pos) {
        Ok(ClassCharacter(after:, ..)) ->
          parse_class_strings(ctx, after, length + 1, strings:)
        Ok(CharacterClassEscape(..)) -> Error(InvalidClassCharacter(pos))
        error -> error
      }
  }
}

// §22.2.1 SyntaxCharacter
pub fn is_syntax_char(ch: String) -> Bool {
  case ch {
    "^" | "$" | "\\" | "." | "*" | "+" | "?" -> True
    "(" | ")" | "[" | "]" | "{" | "}" | "|" -> True
    _ -> False
  }
}

// §22.2.1 ClassSetSyntaxCharacter
fn is_class_set_syntax_char(ch: String) -> Bool {
  case ch {
    "(" | ")" | "[" | "]" | "{" | "}" | "/" | "-" | "\\" | "|" -> True
    _ -> False
  }
}

// §22.2.1 ClassSetReservedDoublePunctuator, when doubled
fn is_class_set_reserved_punctuator(ch: String) -> Bool {
  case ch {
    "&" | "!" | "#" | "$" | "%" | "*" | "+" | "," | "." -> True
    ":" | ";" | "<" | "=" | ">" | "?" | "@" | "^" | "`" | "~" -> True
    _ -> False
  }
}

// §22.2.1 ClassSetReservedPunctuator, which a backslash can go before
fn is_class_set_escape(ch: String) -> Bool {
  case ch {
    "&" | "-" | "!" | "#" | "%" | "," | ":" -> True
    ";" | "<" | "=" | ">" | "@" | "`" | "~" -> True
    _ -> False
  }
}

fn parse_group_name(
  ctx: PatternContext,
  pos: Int,
) -> Result(#(String, Int), PatternError) {
  parse_group_name_loop(ctx, pos, is_first: True, acc: [])
}

fn parse_group_name_loop(
  ctx: PatternContext,
  pos: Int,
  is_first is_first: Bool,
  acc acc: List(UtfCodepoint),
) -> Result(#(String, Int), PatternError) {
  case codepoint_at(ctx, pos), is_first {
    None, _ -> Error(UnterminatedGroupName(pos))
    Some(CodePoint(0x3E, _)), True -> Error(EmptyGroupName(pos))
    Some(CodePoint(0x3E, _)), False ->
      Ok(#(string.from_utf_codepoints(list.reverse(acc)), pos + 1))
    Some(CodePoint(0x5C, _)), _ -> {
      use lead <- result.try(group_name_escape(ctx, pos))
      let parse_trail = fn(at) {
        option.from_result(group_name_escape(ctx, at))
      }
      let Escaped(next, code) = join_trailing_surrogate(lead, parse_trail)
      group_name_char(ctx, pos, code, next, is_first, acc)
    }
    Some(CodePoint(value:, width:)), _ ->
      group_name_char(ctx, pos, value, pos + width, is_first, acc)
  }
}

fn group_name_char(
  ctx: PatternContext,
  pos: Int,
  code: Int,
  next: Int,
  is_first is_first: Bool,
  acc acc: List(UtfCodepoint),
) -> Result(#(String, Int), PatternError) {
  let invalid = InvalidGroupName(pos)
  use <- bool.guard(
    !lexer.validate_identifier_codepoint(code, is_first),
    Error(invalid),
  )
  use encoded <- result.try(
    string.utf_codepoint(code) |> result.replace_error(invalid),
  )
  parse_group_name_loop(ctx, next, is_first: False, acc: [encoded, ..acc])
}

// group names always take the u flag escape forms
fn group_name_escape(
  ctx: PatternContext,
  pos: Int,
) -> Result(Escaped, PatternError) {
  let invalid = InvalidGroupName(pos)
  use <- bool.guard(ascii_at(ctx, pos + 1) != Some("u"), Error(invalid))
  case hex4_at(ctx, pos + 2) {
    Some(code) -> Ok(Escaped(pos + 6, code))
    None -> braced_unicode_escape(ctx, pos) |> result.replace_error(invalid)
  }
}

type PropertyEscapeKind {
  ValidProperty
  StringsProperty
  InvalidProperty
}

@external(erlang, "arc_regex_props_ffi", "classify_lone")
fn classify_lone(name: String) -> PropertyEscapeKind

@external(erlang, "arc_regex_props_ffi", "classify_pair")
fn classify_pair(name: String, value: String) -> PropertyEscapeKind

fn skip_property_chars(ctx: PatternContext, pos: Int) -> Int {
  let continues = case ascii_at(ctx, pos) {
    Some("_") -> True
    Some(ch) -> digits.is_ascii_alnum_code(ascii_code(ch))
    None -> False
  }
  case continues {
    True -> skip_property_chars(ctx, pos + 1)
    False -> pos
  }
}

fn property_escape(
  ctx: PatternContext,
  pos: Int,
  allow_strings allow_strings: Bool,
) -> Result(ClassAtom, PatternError) {
  let invalid = Error(InvalidPropertyName(pos))
  use <- bool.guard(ascii_at(ctx, pos + 2) != Some("{"), invalid)
  let name_start = pos + 3
  let name_end = skip_property_chars(ctx, name_start)
  let name = bytes.unsafe_slice(ctx.bytes, name_start, name_end - name_start)
  case ascii_at(ctx, name_end) {
    Some("}") ->
      case classify_lone(name), allow_strings {
        ValidProperty, _ ->
          Ok(CharacterClassEscape(after: name_end + 1, strings: False))
        StringsProperty, True ->
          Ok(CharacterClassEscape(after: name_end + 1, strings: True))
        StringsProperty, False -> Error(PropertyOfStringsRequiresVFlag(pos))
        InvalidProperty, _ -> invalid
      }
    Some("=") -> {
      let value_start = name_end + 1
      let value_end = skip_property_chars(ctx, value_start)
      let value =
        bytes.unsafe_slice(ctx.bytes, value_start, value_end - value_start)
      use <- bool.guard(ascii_at(ctx, value_end) != Some("}"), invalid)
      case classify_pair(name, value) {
        ValidProperty ->
          Ok(CharacterClassEscape(after: value_end + 1, strings: False))
        StringsProperty | InvalidProperty -> invalid
      }
    }
    _ -> invalid
  }
}
