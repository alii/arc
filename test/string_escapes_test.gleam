// the value of string and template literals, with escapes at every distance
// from the start and from each other, since the text between them is read
// several bytes at a time

import arc/internal/unsafe
import arc/parser
import arc/parser/ast
import gleam/int
import gleam/list
import gleam/option.{None}
import gleam/string

fn first_expr(source: String) -> ast.Expression {
  let assert Ok(#(ast.Script([ast.StmtWithLine(statement:, ..), ..]), _scopes)) =
    parser.parse(source, parser.Script)
  let assert ast.ExpressionStatement(expression:, ..) = statement
  expression
}

fn string_value(text: String) -> String {
  let assert ast.StringLiteral(value:, ..) = first_expr("'" <> text <> "'")
  value
}

fn template_value(text: String) -> String {
  let assert ast.TemplateLiteral(parts: ast.TemplateParts(head:, tail: []), ..) =
    first_expr("`" <> text <> "`")
  head
}

const escapes = [
  #("\\n", "\n"),
  #("\\b\\v", "\u{8}\u{b}"),
  #("\\\\", "\\"),
  #("\\'\\q", "'q"),
  #("\\é", "é"),
  #("\\0", "\u{0}"),
  #("\\x41\\xe9", "Aé"),
  #("\\u0416", "Ж"),
  #("\\u{1F600}", "😀"),
  #("\\uD83D\\uDE00", "😀"),
  #("\\uD83D\\u{DE00}", "😀"),
  #("\\\r\n\\\n", ""),
  #("\\\u{2028}", ""),
]

// half a surrogate pair keeps its value, in the three bytes utf-8 would take for it
fn halves() -> List(#(String, String)) {
  [
    #("\\uD83D\\n", unsafe.coerce(<<0xED, 0xA0, 0xBD, "\n">>)),
    #("\\uD83D", unsafe.coerce(<<0xED, 0xA0, 0xBD>>)),
    #(
      "\\uD83Dx\\u{DE00}",
      unsafe.coerce(<<0xED, 0xA0, 0xBD, "x", 0xED, 0xB8, 0x80>>),
    ),
    #("\\uDE00\\uD83D\\uDE00", unsafe.coerce(<<0xED, 0xB8, 0x80, "😀">>)),
  ]
}

const octal_escapes = [
  #("\\101", "A"),
  #("\\3777", "ÿ7"),
  #("\\47", "'"),
  #("\\78", "\u{7}8"),
  #("\\08", "\u{0}8"),
  #("\\8\\9", "89"),
]

pub fn escapes_at_every_distance_test() {
  use #(written, meant) <- list.each(
    list.flatten([escapes, halves(), octal_escapes]),
  )
  use Nil, at <- int.range(from: 0, to: 18, with: Nil)
  let text = string.repeat("é", at / 9) <> string.repeat("x", at)
  assert string_value(text <> written <> text <> written <> "y")
    == text <> meant <> text <> meant <> "y"
}

pub fn template_escapes_at_every_distance_test() {
  use #(written, meant) <- list.each(list.append(escapes, halves()))
  use Nil, at <- int.range(from: 0, to: 18, with: Nil)
  let text = string.repeat("x", at)
  assert template_value(text <> written <> text <> written <> "y")
    == text <> meant <> text <> meant <> "y"
}

pub fn tagged_template_with_a_bad_escape_has_no_value_test() {
  use escape <- list.each(["\\x4", "\\u{110000}", "\\u12", "\\01", "\\8"])
  let assert ast.TaggedTemplateExpression(
    parts: ast.TemplateParts(head: ast.TemplateQuasi(cooked:, raw:), ..),
    ..,
  ) = first_expr("tag`12345678" <> escape <> "`")
  assert cooked == None
  assert raw == "12345678" <> escape
}
