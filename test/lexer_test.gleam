import arc/parser/lexer
import arc/parser/token.{
  type SourceKind, type TokenKind, type Tokens, Comma, Eof, Escaped, Function,
  HtmlCommentInModule, Identifier, Illegal, Legacy, LexFailure, ModuleSource,
  Number, Plain, Plus, RightBrace, ScriptSource, Semicolon, Slash, Source,
  StringLiteral, TemplateHead, TemplateLiteral, Token, Unread,
  UnterminatedBlockComment,
}
import gleam/int
import gleam/list
import gleam/string

fn unread(text: String, kind: SourceKind) -> Tokens {
  Unread(pos: 0, line: 1, source: Source(bytes: <<text:utf8>>, kind:))
}

// every token up to the end, going on with `next` where a read stopped
fn all(tokens: Tokens, next: fn(Tokens) -> Tokens) -> List(Tokens) {
  case next(tokens) {
    Token(kind: Eof, ..) as last -> [last]
    Token(rest:, ..) as token -> [token, ..all(rest, next)]
    Unread(..) -> panic as "nothing was read"
  }
}

fn seen(tokens: List(Tokens)) -> List(#(TokenKind, String, Int, Int, Int)) {
  list.filter_map(tokens, fn(token) {
    case token {
      Token(kind:, value:, pos:, end:, line:, ..) ->
        Ok(#(kind, value, pos, end, line))
      Unread(..) -> Error(Nil)
    }
  })
}

fn read_all(text: String) -> List(#(TokenKind, String, Int, Int, Int)) {
  unread(text, ScriptSource) |> all(lexer.read) |> seen
}

pub fn words_that_start_with_a_keyword_are_names_test() {
  assert read_all("function functions in$ format v\u{3c0}")
    == [
      #(Function, "function", 0, 8, 1),
      #(Identifier, "functions", 9, 18, 1),
      #(Identifier, "in$", 19, 22, 1),
      #(Identifier, "format", 23, 29, 1),
      #(Identifier, "v\u{3c0}", 30, 33, 1),
      #(Eof, "", 33, 33, 1),
    ]
}

pub fn a_read_stops_before_what_the_parser_decides_test() {
  let assert Token(
    kind: Identifier,
    rest: Token(kind: Slash, rest: Unread(pos: 3, ..), ..),
    ..,
  ) = lexer.read(unread("a /b/g", ScriptSource))
  let assert Token(kind: RightBrace, rest: Unread(pos: 1, ..), ..) =
    lexer.read(unread("}`", ScriptSource))
}

pub fn a_read_is_bounded_and_goes_on_where_it_stopped_test() {
  let text = list.repeat("a,\n1+'b',", 200) |> string.concat
  let tokens = all(unread(text, ScriptSource), lexer.read)
  assert list.length(tokens) == 1201
  assert list.any(tokens, fn(token) {
    case token {
      Token(kind: Comma, rest: Unread(..), ..) -> True
      _ -> False
    }
  })
  assert seen(tokens) == seen(all(unread(text, ScriptSource), lexer.look))
  let assert Ok(#(Comma, ",", 1799, 1800, 201)) =
    list.last(list.take(seen(tokens), 1200))
}

pub fn comments_of_every_length_test() {
  use length <- list.each(int.range(0, 40, [], list.prepend))
  use char <- list.each(["x", "*", " ", "\t", "\u{e9}"])
  let text = string.repeat(char, length)
  let end = string.byte_size(text)
  assert read_all("//" <> text <> "\r\n;")
    == [#(Semicolon, ";", end + 4, end + 5, 2), #(Eof, "", end + 5, end + 5, 2)]
  assert read_all("/*" <> text <> "\n" <> text <> "*/;")
    == [
      #(Semicolon, ";", 2 * end + 5, 2 * end + 6, 2),
      #(Eof, "", 2 * end + 6, 2 * end + 6, 2),
    ]
}

pub fn a_block_comment_without_an_end_fails_at_the_end_test() {
  assert read_all("a/*\n\n")
    == [
      #(Identifier, "a", 0, 1, 1),
      #(LexFailure(UnterminatedBlockComment(5)), "", 5, 5, 3),
      #(Eof, "", 5, 5, 3),
    ]
}

pub fn html_comments_are_for_scripts_test() {
  let kinds = fn(text, kind) {
    unread(text, kind)
    |> all(lexer.read)
    |> seen
    |> list.map(fn(token) { token.0 })
  }
  assert kinds("--> a\n1 <!-- b\n/**/ --> c\n2", ScriptSource)
    == [Number, Number, Eof]
  // only at the start of a line
  assert list.length(kinds("1 --> 2", ScriptSource)) == 5
  assert kinds("1\n--> a", ModuleSource)
    == [Number, LexFailure(HtmlCommentInModule(2)), Eof]
}

pub fn a_token_has_the_line_it_starts_on_test() {
  assert read_all("'a\\\n\\\r\nb'+`\n\r\n\u{2028}`+1")
    == [
      #(StringLiteral, "a\\\n\\\r\nb", 0, 9, 1),
      #(Plus, "+", 9, 10, 3),
      #(TemplateLiteral, "", 10, 18, 3),
      #(Plus, "+", 18, 19, 6),
      #(Number, "1", 19, 20, 6),
      #(Eof, "", 20, 20, 6),
    ]
}

pub fn a_template_goes_on_after_its_substitution_test() {
  let source = Source(bytes: <<"`a${b}\n$\\`${c}`":utf8>>, kind: ScriptSource)
  let assert Token(
    kind: TemplateHead,
    end: 4,
    rest: Token(kind: Identifier, rest: Token(kind: RightBrace, pos:, ..), ..),
    ..,
  ) = lexer.read(Unread(pos: 0, line: 1, source:))
  let assert Token(
    kind: TemplateHead,
    pos: 5,
    end: 12,
    line: 1,
    rest: Token(kind: Identifier, line: 2, ..),
    ..,
  ) = lexer.read_template_continuation(source, pos, 1)
}

pub fn spelling_test() {
  let spelling = fn(text) {
    let assert Token(spelling:, ..) = lexer.read(unread(text, ScriptSource))
    spelling
  }
  assert list.map(
      ["a", "\\u0061", "'a'", "'\\n'", "'\\u{61}'", "0.5", "0x10", "1e3"],
      spelling,
    )
    == [Plain, Escaped, Plain, Escaped, Escaped, Plain, Plain, Plain]
  assert list.map(["'\\07'", "'\\07\\n'", "'\\8'", "010", "08.5"], spelling)
    == [Legacy, Legacy, Legacy, Legacy, Legacy]
}

pub fn what_is_wrong_in_a_number_is_one_illegal_token_test() {
  let first = fn(text) {
    let assert [token, ..] = read_all(text)
    #(token.0, token.1)
  }
  assert list.map(["1_", "3in", "0x", "1n2", "01n", "1e+"], first)
    == [
      #(Illegal, "1"),
      #(Illegal, "3in"),
      #(Illegal, "0"),
      #(Number, "1n"),
      #(Illegal, "0"),
      #(Illegal, "1"),
    ]
}
