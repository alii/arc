pub type PatternError {
  UnterminatedRegex(pos: Int)
  DuplicateFlag(pos: Int, flag: String)
  InvalidFlag(pos: Int, flag: String)
  ExclusiveUnicodeFlags(pos: Int)
  UnmatchedParen(pos: Int)
  NothingToRepeat(pos: Int)
  DuplicateGroupName(pos: Int)
  LoneQuantifierBrackets(pos: Int)
  LoneClassBracket(pos: Int)
  MissingClosingParen(pos: Int)
  OutOfOrderQuantifier(pos: Int)
  InvalidEscape(pos: Int)
  BackReferenceOutOfRange(pos: Int)
  InvalidDecimalEscape(pos: Int)
  InvalidHexEscape(pos: Int)
  InvalidNamedReference(pos: Int)
  BackslashAtEnd(pos: Int)
  InvalidUnicodeEscape(pos: Int)
  InvalidUnicodeEscapeValue(pos: Int)
  UnterminatedClass(pos: Int)
  InvalidClassRange(pos: Int)
  OutOfOrderClassRange(pos: Int)
  InvalidClassEscape(pos: Int)
  InvalidClassSetOperation(pos: Int)
  InvalidClassCharacter(pos: Int)
  ReservedDoublePunctuator(pos: Int)
  UnterminatedGroupName(pos: Int)
  EmptyGroupName(pos: Int)
  InvalidGroupName(pos: Int)
  InvalidModifierFlags(pos: Int)
  EmptyModifiers(pos: Int)
  RepeatedModifierFlag(pos: Int)
  InvalidPropertyName(pos: Int)
  PropertyOfStringsRequiresVFlag(pos: Int)
}

/// what v8 says of `/pattern/flags`
pub fn to_string(e: PatternError, pattern: String, flags: String) -> String {
  case e {
    UnterminatedRegex(_) -> "Invalid regular expression: missing /"
    DuplicateFlag(..) | InvalidFlag(..) | ExclusiveUnicodeFlags(_) ->
      "Invalid regular expression flags"
    _ ->
      "Invalid regular expression: /"
      <> pattern
      <> "/"
      <> flags
      <> ": "
      <> reason(e)
  }
}

/// what v8 says of `new RegExp(pattern, flags)`
pub fn in_constructor(
  e: PatternError,
  pattern: String,
  flags: String,
) -> String {
  case e {
    DuplicateFlag(..) | InvalidFlag(..) | ExclusiveUnicodeFlags(_) ->
      "Invalid flags supplied to RegExp constructor '" <> flags <> "'"
    _ -> to_string(e, pattern, flags)
  }
}

fn reason(e: PatternError) -> String {
  case e {
    UnterminatedRegex(_) -> "missing /"
    DuplicateFlag(..) | InvalidFlag(..) | ExclusiveUnicodeFlags(_) ->
      "Invalid flags"
    UnmatchedParen(_) -> "Unmatched ')'"
    NothingToRepeat(_) -> "Nothing to repeat"
    DuplicateGroupName(_) -> "Duplicate capture group name"
    LoneQuantifierBrackets(_) | LoneClassBracket(_) ->
      "Lone quantifier brackets"
    MissingClosingParen(_) -> "Unterminated group"
    OutOfOrderQuantifier(_) -> "numbers out of order in {} quantifier"
    InvalidEscape(_)
    | InvalidHexEscape(_)
    | BackReferenceOutOfRange(_)
    | InvalidClassEscape(_) -> "Invalid escape"
    InvalidDecimalEscape(_) -> "Invalid decimal escape"
    InvalidNamedReference(_) -> "Invalid named reference"
    BackslashAtEnd(_) -> "\\ at end of pattern"
    InvalidUnicodeEscape(_) | InvalidUnicodeEscapeValue(_) ->
      "Invalid Unicode escape"
    UnterminatedClass(_) -> "Unterminated character class"
    InvalidClassRange(_) -> "Invalid character class"
    OutOfOrderClassRange(_) -> "Range out of order in character class"
    InvalidClassSetOperation(_) | ReservedDoublePunctuator(_) ->
      "Invalid set operation in character class"
    InvalidClassCharacter(_) -> "Invalid character in character class"
    UnterminatedGroupName(_) | EmptyGroupName(_) | InvalidGroupName(_) ->
      "Invalid capture group name"
    InvalidModifierFlags(_) -> "Invalid group"
    EmptyModifiers(_) -> "Invalid flag group"
    RepeatedModifierFlag(_) -> "Repeated flag in flag group"
    InvalidPropertyName(_) | PropertyOfStringsRequiresVFlag(_) ->
      "Invalid property name"
  }
}
