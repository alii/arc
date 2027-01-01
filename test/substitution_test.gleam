import arc/rt/builtins/substitution.{
  type Segment, After, Before, Capture, Literal, Matched, NamedCapture,
}

const combining_acute = "\u{0301}"

fn tokenize(template: String) -> List(Segment) {
  substitution.tokenize(template, captures: 11, named: False)
}

// getsubstitution works on code units, not graphemes

pub fn dollar_escape_before_a_combining_mark_still_matches_test() {
  assert tokenize("$&" <> combining_acute)
    == [Matched, Literal(combining_acute)]
}

pub fn capture_escape_before_a_combining_mark_still_matches_test() {
  assert tokenize("$1" <> combining_acute)
    == [Capture(1), Literal(combining_acute)]
}

pub fn dollar_dollar_before_a_combining_mark_still_matches_test() {
  assert tokenize("$$" <> combining_acute) == [Literal("$" <> combining_acute)]
}

pub fn dollars_in_a_row_test() {
  assert tokenize("$") == [Literal("$")]
  assert tokenize("$$$") == [Literal("$$")]
  assert tokenize("$$1") == [Literal("$1")]
  assert tokenize("$$$1") == [Literal("$"), Capture(1)]
  assert tokenize("a$$$$b") == [Literal("a$$b")]
}

pub fn a_template_without_dollar_is_one_literal_test() {
  assert tokenize("plain") == [Literal("plain")]
  assert tokenize("") == []
}

pub fn every_escape_test() {
  assert tokenize("a$`b$'c$&d$xe")
    == [
      Literal("a"),
      Before,
      Literal("b"),
      After,
      Literal("c"),
      Matched,
      Literal("d$xe"),
    ]
}

pub fn a_second_digit_counts_if_there_are_as_many_captures_test() {
  assert tokenize("$11") == [Capture(11)]
  assert tokenize("$12") == [Capture(1), Literal("2")]
  assert tokenize("$111") == [Capture(11), Literal("1")]
  assert tokenize("$01") == [Capture(1)]
  assert tokenize("$10") == [Capture(10)]
  assert tokenize("$0 $00 $20")
    == [Literal("$0 $00 "), Capture(2), Literal("0")]
  assert substitution.tokenize("$1$2", captures: 1, named: False)
    == [Capture(1), Literal("$2")]
}

pub fn plain_mode_keeps_dollar_angle_literal_test() {
  assert tokenize("$<a>") == [Literal("$<a>")]
}

pub fn named_mode_scans_a_group_name_test() {
  assert substitution.tokenize("x$<a>y$1$<$b$$c>$$", captures: 1, named: True)
    == [
      Literal("x"),
      NamedCapture("a"),
      Literal("y"),
      Capture(1),
      NamedCapture("$b$$c"),
      Literal("$"),
    ]
}

pub fn named_mode_keeps_an_unterminated_group_name_literal_test() {
  assert substitution.tokenize("$<a$1", captures: 1, named: True)
    == [Literal("$<a"), Capture(1)]
}
