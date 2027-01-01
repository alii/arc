// which patterns are wrong, where, and why

import arc/parser/regex.{type RegexMode, Legacy, RegexFlags, Unicode}
import arc/parser/regex_error.{
  DuplicateGroupName, InvalidClassRange, InvalidNamedReference, LoneClassBracket,
  LoneQuantifierBrackets, MissingClosingParen, NothingToRepeat,
  OutOfOrderClassRange, OutOfOrderQuantifier, UnmatchedParen, UnterminatedClass,
}
import gleam/bit_array

fn check(pattern: String, mode: RegexMode) {
  let bytes = bit_array.from_string(pattern)
  let size = bit_array.byte_size(bytes)
  // what surrounds the pattern must not count
  let text = <<"/":utf8, bytes:bits, ")]}/":utf8>>
  regex.validate_pattern(text, 1, size + 1, RegexFlags(mode:, text: ""))
}

pub fn good_patterns_test() {
  assert check("^(a|b(?:c[^\\]-])+?)*\\b$", Legacy) == Ok(Nil)
  assert check("(?=a)*a{b}]}", Legacy) == Ok(Nil)
  assert check("(?<a>x)|(?<a>y)(?<b>\\k<a>)", Unicode) == Ok(Nil)
  assert check("é{1,2}[é-😀\\w-]", Unicode) == Ok(Nil)
}

pub fn group_errors_test() {
  assert check("a(b(c)", Legacy) == Error(MissingClosingParen(7))
  assert check("a(b))c", Legacy) == Error(UnmatchedParen(5))
  assert check("(?<a>x)(y(?<a>z))", Legacy) == Error(DuplicateGroupName(8))
  assert check("(?<a>x|(?<a>z))", Legacy) == Error(DuplicateGroupName(1))
  assert check("(?<a>x)\\k<b>", Legacy) == Error(InvalidNamedReference(8))
}

pub fn quantifier_errors_test() {
  assert check("a|*", Legacy) == Error(NothingToRepeat(3))
  assert check("a**", Legacy) == Error(NothingToRepeat(3))
  assert check("{2}", Legacy) == Error(NothingToRepeat(1))
  assert check("^*", Legacy) == Error(NothingToRepeat(2))
  assert check("(?<=a)?", Legacy) == Error(NothingToRepeat(7))
  assert check("(?=a)*", Unicode) == Error(NothingToRepeat(6))
  assert check("a{3,2}", Legacy) == Error(OutOfOrderQuantifier(2))
  assert check("a{b", Unicode) == Error(LoneQuantifierBrackets(2))
}

pub fn class_errors_test() {
  assert check("[a\\]", Legacy) == Error(UnterminatedClass(5))
  assert check("[ab-a]", Legacy) == Error(OutOfOrderClassRange(3))
  assert check("[\\w-a]", Legacy) == Ok(Nil)
  assert check("[\\w-a]", Unicode) == Error(InvalidClassRange(2))
  assert check("a]", Unicode) == Error(LoneClassBracket(2))
}
