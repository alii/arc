import arc/internal/bytes.{byte_at, drop_start, unsafe_slice}
import arc/internal/digits
import arc/parser/token.{
  type LexError, type Source, type Spelling, type TokenKind, type Tokens,
  Ampersand, AmpersandAmpersand, AmpersandAmpersandEqual, AmpersandEqual, Arrow,
  As, Async, Await, Bang, BangEqual, BangEqualEqual, Break, Caret, CaretEqual,
  Case, Catch, Class, Colon, Comma, ConsecutiveNumericSeparator, Const, Continue,
  Debugger, Default, Delete, Do, Dot, DotDotDot, Else, Eof, Equal, EqualEqual,
  EqualEqualEqual, Escaped, ExpectedBinaryDigits, ExpectedExponentDigits,
  ExpectedHexDigits, ExpectedOctalDigits, Export, Extends, FalseLiteral, Finally,
  For, From, Function, GreaterThan, GreaterThanEqual, GreaterThanGreaterThan,
  GreaterThanGreaterThanEqual, GreaterThanGreaterThanGreaterThan,
  GreaterThanGreaterThanGreaterThanEqual, HtmlCommentInModule, Identifier, If,
  Illegal, Import, In, Instanceof, InvalidBigIntLiteral,
  InvalidHexEscapeSequence, InvalidUnicodeEscapeSequence,
  LeadingNumericSeparator, LeftBrace, LeftBracket, LeftParen, Legacy, LessThan,
  LessThanEqual, LessThanLessThan, LessThanLessThanEqual, Let, LexFailure, Minus,
  MinusEqual, MinusMinus, ModuleSource, New, Null, Number, Of, Percent,
  PercentEqual, Pipe, PipeEqual, PipePipe, PipePipeEqual, Plain, Plus, PlusEqual,
  PlusPlus, Question, QuestionDot, QuestionQuestion, QuestionQuestionEqual,
  Return, RightBrace, RightBracket, RightParen, ScriptSource, Semicolon, Slash,
  SlashEqual, Star, StarEqual, StarStar, StarStarEqual, Static, StringLiteral,
  Super, Switch, TemplateHead, TemplateLiteral, This, Throw, Tilde, Token,
  TrailingNumericSeparator, TrueLiteral, Try, Typeof, Undefined, Unread,
  UnterminatedBlockComment, Var, Void, While, With, Yield, keyword_or_identifier,
}
import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string

// how many tokens one read makes at most, so a long table of data is not all
// held as tokens at once
const tokens_per_read = 64

// what a look ahead reads is dropped and read again later
const tokens_per_look = 4

/// reads on from where the last read stopped
pub fn read(tokens: Tokens) -> Tokens {
  read_some(tokens, tokens_per_read)
}

/// like read, to see what comes next without going there
pub fn look(tokens: Tokens) -> Tokens {
  read_some(tokens, tokens_per_look)
}

fn read_some(tokens: Tokens, room: Int) -> Tokens {
  case tokens {
    Token(..) -> tokens
    // `-->` at the very start counts as at the start of a line
    Unread(pos: 0, line:, source:) -> resume(source, 0, line, line - 1, room)
    Unread(pos:, line:, source:) -> resume(source, pos, line, line, room)
  }
}

fn resume(
  source: Source,
  pos: Int,
  line: Int,
  last_line: Int,
  room: Int,
) -> Tokens {
  case source.bytes {
    <<_:bytes-size(pos), rest:bytes>> ->
      scan(rest, source, pos, line, last_line, room)
    _ -> token(Eof, "", pos, pos, line, Unread(pos, line, source))
  }
}

fn token(
  kind: TokenKind,
  value: String,
  pos: Int,
  end: Int,
  line: Int,
  rest: Tokens,
) -> Tokens {
  Token(kind:, value:, pos:, end:, line:, spelling: Plain, rest:)
}

// what comes after a token that ends at `pos`
fn scan_on(
  rest: BitArray,
  source: Source,
  pos: Int,
  line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<rest:bytes>> if room > 0 -> scan(rest, source, pos, line, line, room - 1)
    _ -> Unread(pos, line, source)
  }
}

// the same for a token that was not read in the one pass
fn resume_on(source: Source, pos: Int, line: Int, room: Int) -> Tokens {
  case room > 0 {
    True -> resume(source, pos, line, line, room - 1)
    False -> Unread(pos, line, source)
  }
}

// one pass over the text that keeps the same match context from token to
// token, so a token costs its record and its text and nothing else
fn scan(
  rest: BitArray,
  source: Source,
  pos: Int,
  line: Int,
  // the line of the last token's end
  last_line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<" ", rest:bytes>> -> scan(rest, source, pos + 1, line, last_line, room)
    <<"\n", rest:bytes>> ->
      skip_indent(rest, source, pos + 1, line + 1, last_line, room)
    <<"\r\n", rest:bytes>> ->
      skip_indent(rest, source, pos + 2, line + 1, last_line, room)
    <<"\r", rest:bytes>> ->
      skip_indent(rest, source, pos + 1, line + 1, last_line, room)
    // tab, vt, ff
    <<0x09, rest:bytes>> | <<0x0B, rest:bytes>> | <<0x0C, rest:bytes>> ->
      scan(rest, source, pos + 1, line, last_line, room)
    <<"//", rest:bytes>> -> skip_line_comment(rest, source, pos + 2, line, room)
    <<"/*", rest:bytes>> ->
      skip_block_comment(rest, source, pos + 2, line, last_line, room)
    <<"<!--", rest:bytes>> ->
      case source.kind {
        ModuleSource -> failure(source, HtmlCommentInModule(pos), line)
        ScriptSource -> skip_line_comment(rest, source, pos + 4, line, room)
      }
    <<"-->", rest:bytes>> if line > last_line ->
      case source.kind {
        ModuleSource -> failure(source, HtmlCommentInModule(pos), line)
        ScriptSource -> skip_line_comment(rest, source, pos + 3, line, room)
      }
    <<"#!", rest:bytes>> if pos == 0 ->
      skip_line_comment(rest, source, pos + 2, line, room)

    <<"(", rest:bytes>> ->
      finish(rest, source, LeftParen, "(", pos, pos + 1, line, room)
    <<")", rest:bytes>> ->
      finish(rest, source, RightParen, ")", pos, pos + 1, line, room)
    <<"{", rest:bytes>> ->
      finish(rest, source, LeftBrace, "{", pos, pos + 1, line, room)
    <<"[", rest:bytes>> ->
      finish(rest, source, LeftBracket, "[", pos, pos + 1, line, room)
    <<"]", rest:bytes>> ->
      finish(rest, source, RightBracket, "]", pos, pos + 1, line, room)
    <<";", rest:bytes>> ->
      finish(rest, source, Semicolon, ";", pos, pos + 1, line, room)
    <<",", rest:bytes>> ->
      finish(rest, source, Comma, ",", pos, pos + 1, line, room)
    <<"~", rest:bytes>> ->
      finish(rest, source, Tilde, "~", pos, pos + 1, line, room)
    <<":", rest:bytes>> ->
      finish(rest, source, Colon, ":", pos, pos + 1, line, room)
    // the parser says what follows these: a template goes on after a }, and a
    // / may start a regex
    <<"}", _:bytes>> -> last_mark(source, RightBrace, "}", pos, pos + 1, line)
    <<"/=", _:bytes>> -> last_mark(source, SlashEqual, "/=", pos, pos + 2, line)
    <<"/", _:bytes>> -> last_mark(source, Slash, "/", pos, pos + 1, line)

    <<"...", rest:bytes>> ->
      finish(rest, source, DotDotDot, "...", pos, pos + 3, line, room)
    <<".", d, rest:bytes>> if d >= 0x30 && d <= 0x39 ->
      read_fraction(rest, source, pos, pos + 2, line, room)
    <<".", rest:bytes>> ->
      finish(rest, source, Dot, ".", pos, pos + 1, line, room)

    <<"++", rest:bytes>> ->
      finish(rest, source, PlusPlus, "++", pos, pos + 2, line, room)
    <<"+=", rest:bytes>> ->
      finish(rest, source, PlusEqual, "+=", pos, pos + 2, line, room)
    <<"+", rest:bytes>> ->
      finish(rest, source, Plus, "+", pos, pos + 1, line, room)
    <<"--", rest:bytes>> ->
      finish(rest, source, MinusMinus, "--", pos, pos + 2, line, room)
    <<"-=", rest:bytes>> ->
      finish(rest, source, MinusEqual, "-=", pos, pos + 2, line, room)
    <<"-", rest:bytes>> ->
      finish(rest, source, Minus, "-", pos, pos + 1, line, room)
    <<"**=", rest:bytes>> ->
      finish(rest, source, StarStarEqual, "**=", pos, pos + 3, line, room)
    <<"**", rest:bytes>> ->
      finish(rest, source, StarStar, "**", pos, pos + 2, line, room)
    <<"*=", rest:bytes>> ->
      finish(rest, source, StarEqual, "*=", pos, pos + 2, line, room)
    <<"*", rest:bytes>> ->
      finish(rest, source, Star, "*", pos, pos + 1, line, room)
    <<"%=", rest:bytes>> ->
      finish(rest, source, PercentEqual, "%=", pos, pos + 2, line, room)
    <<"%", rest:bytes>> ->
      finish(rest, source, Percent, "%", pos, pos + 1, line, room)
    <<"===", rest:bytes>> ->
      finish(rest, source, EqualEqualEqual, "===", pos, pos + 3, line, room)
    <<"==", rest:bytes>> ->
      finish(rest, source, EqualEqual, "==", pos, pos + 2, line, room)
    <<"=>", rest:bytes>> ->
      finish(rest, source, Arrow, "=>", pos, pos + 2, line, room)
    <<"=", rest:bytes>> ->
      finish(rest, source, Equal, "=", pos, pos + 1, line, room)
    <<"!==", rest:bytes>> ->
      finish(rest, source, BangEqualEqual, "!==", pos, pos + 3, line, room)
    <<"!=", rest:bytes>> ->
      finish(rest, source, BangEqual, "!=", pos, pos + 2, line, room)
    <<"!", rest:bytes>> ->
      finish(rest, source, Bang, "!", pos, pos + 1, line, room)
    <<"<<=", rest:bytes>> ->
      finish(
        rest,
        source,
        LessThanLessThanEqual,
        "<<=",
        pos,
        pos + 3,
        line,
        room,
      )
    <<"<<", rest:bytes>> ->
      finish(rest, source, LessThanLessThan, "<<", pos, pos + 2, line, room)
    <<"<=", rest:bytes>> ->
      finish(rest, source, LessThanEqual, "<=", pos, pos + 2, line, room)
    <<"<", rest:bytes>> ->
      finish(rest, source, LessThan, "<", pos, pos + 1, line, room)
    <<">>>=", rest:bytes>> ->
      finish(
        rest,
        source,
        GreaterThanGreaterThanGreaterThanEqual,
        ">>>=",
        pos,
        pos + 4,
        line,
        room,
      )
    <<">>>", rest:bytes>> ->
      finish(
        rest,
        source,
        GreaterThanGreaterThanGreaterThan,
        ">>>",
        pos,
        pos + 3,
        line,
        room,
      )
    <<">>=", rest:bytes>> ->
      finish(
        rest,
        source,
        GreaterThanGreaterThanEqual,
        ">>=",
        pos,
        pos + 3,
        line,
        room,
      )
    <<">>", rest:bytes>> ->
      finish(
        rest,
        source,
        GreaterThanGreaterThan,
        ">>",
        pos,
        pos + 2,
        line,
        room,
      )
    <<">=", rest:bytes>> ->
      finish(rest, source, GreaterThanEqual, ">=", pos, pos + 2, line, room)
    <<">", rest:bytes>> ->
      finish(rest, source, GreaterThan, ">", pos, pos + 1, line, room)
    <<"&&=", rest:bytes>> ->
      finish(
        rest,
        source,
        AmpersandAmpersandEqual,
        "&&=",
        pos,
        pos + 3,
        line,
        room,
      )
    <<"&&", rest:bytes>> ->
      finish(rest, source, AmpersandAmpersand, "&&", pos, pos + 2, line, room)
    <<"&=", rest:bytes>> ->
      finish(rest, source, AmpersandEqual, "&=", pos, pos + 2, line, room)
    <<"&", rest:bytes>> ->
      finish(rest, source, Ampersand, "&", pos, pos + 1, line, room)
    <<"||=", rest:bytes>> ->
      finish(rest, source, PipePipeEqual, "||=", pos, pos + 3, line, room)
    <<"||", rest:bytes>> ->
      finish(rest, source, PipePipe, "||", pos, pos + 2, line, room)
    <<"|=", rest:bytes>> ->
      finish(rest, source, PipeEqual, "|=", pos, pos + 2, line, room)
    <<"|", rest:bytes>> ->
      finish(rest, source, Pipe, "|", pos, pos + 1, line, room)
    <<"^=", rest:bytes>> ->
      finish(rest, source, CaretEqual, "^=", pos, pos + 2, line, room)
    <<"^", rest:bytes>> ->
      finish(rest, source, Caret, "^", pos, pos + 1, line, room)
    <<"??=", rest:bytes>> ->
      finish(
        rest,
        source,
        QuestionQuestionEqual,
        "??=",
        pos,
        pos + 3,
        line,
        room,
      )
    <<"??", rest:bytes>> ->
      finish(rest, source, QuestionQuestion, "??", pos, pos + 2, line, room)
    // `?.5` is `?` then `.5`
    <<"?.", d, _:bytes>> if d >= 0x30 && d <= 0x39 ->
      token(
        Question,
        "?",
        pos,
        pos + 1,
        line,
        resume_on(source, pos + 1, line, room),
      )
    <<"?.", rest:bytes>> ->
      finish(rest, source, QuestionDot, "?.", pos, pos + 2, line, room)
    <<"?", rest:bytes>> ->
      finish(rest, source, Question, "?", pos, pos + 1, line, room)

    <<"\"", rest:bytes>> ->
      read_string(rest, source, pos, pos + 1, line, 0x22, room)
    <<"'", rest:bytes>> ->
      read_string(rest, source, pos, pos + 1, line, 0x27, room)
    <<"`", rest:bytes>> ->
      read_template(rest, source, pos, pos + 1, line, line, room)

    <<"async", rest:bytes>> ->
      read_keyword(rest, source, Async, "async", pos, pos + 5, line, room)
    <<"await", rest:bytes>> ->
      read_keyword(rest, source, Await, "await", pos, pos + 5, line, room)
    <<"as", rest:bytes>> ->
      read_keyword(rest, source, As, "as", pos, pos + 2, line, room)
    <<"break", rest:bytes>> ->
      read_keyword(rest, source, Break, "break", pos, pos + 5, line, room)
    <<"continue", rest:bytes>> ->
      read_keyword(rest, source, Continue, "continue", pos, pos + 8, line, room)
    <<"catch", rest:bytes>> ->
      read_keyword(rest, source, Catch, "catch", pos, pos + 5, line, room)
    <<"class", rest:bytes>> ->
      read_keyword(rest, source, Class, "class", pos, pos + 5, line, room)
    <<"const", rest:bytes>> ->
      read_keyword(rest, source, Const, "const", pos, pos + 5, line, room)
    <<"case", rest:bytes>> ->
      read_keyword(rest, source, Case, "case", pos, pos + 4, line, room)
    <<"debugger", rest:bytes>> ->
      read_keyword(rest, source, Debugger, "debugger", pos, pos + 8, line, room)
    <<"default", rest:bytes>> ->
      read_keyword(rest, source, Default, "default", pos, pos + 7, line, room)
    <<"delete", rest:bytes>> ->
      read_keyword(rest, source, Delete, "delete", pos, pos + 6, line, room)
    <<"do", rest:bytes>> ->
      read_keyword(rest, source, Do, "do", pos, pos + 2, line, room)
    <<"extends", rest:bytes>> ->
      read_keyword(rest, source, Extends, "extends", pos, pos + 7, line, room)
    <<"export", rest:bytes>> ->
      read_keyword(rest, source, Export, "export", pos, pos + 6, line, room)
    <<"else", rest:bytes>> ->
      read_keyword(rest, source, Else, "else", pos, pos + 4, line, room)
    <<"function", rest:bytes>> ->
      read_keyword(rest, source, Function, "function", pos, pos + 8, line, room)
    <<"finally", rest:bytes>> ->
      read_keyword(rest, source, Finally, "finally", pos, pos + 7, line, room)
    <<"false", rest:bytes>> ->
      read_keyword(
        rest,
        source,
        FalseLiteral,
        "false",
        pos,
        pos + 5,
        line,
        room,
      )
    <<"from", rest:bytes>> ->
      read_keyword(rest, source, From, "from", pos, pos + 4, line, room)
    <<"for", rest:bytes>> ->
      read_keyword(rest, source, For, "for", pos, pos + 3, line, room)
    <<"instanceof", rest:bytes>> ->
      read_keyword(
        rest,
        source,
        Instanceof,
        "instanceof",
        pos,
        pos + 10,
        line,
        room,
      )
    <<"import", rest:bytes>> ->
      read_keyword(rest, source, Import, "import", pos, pos + 6, line, room)
    <<"if", rest:bytes>> ->
      read_keyword(rest, source, If, "if", pos, pos + 2, line, room)
    <<"in", rest:bytes>> ->
      read_keyword(rest, source, In, "in", pos, pos + 2, line, room)
    <<"let", rest:bytes>> ->
      read_keyword(rest, source, Let, "let", pos, pos + 3, line, room)
    <<"null", rest:bytes>> ->
      read_keyword(rest, source, Null, "null", pos, pos + 4, line, room)
    <<"new", rest:bytes>> ->
      read_keyword(rest, source, New, "new", pos, pos + 3, line, room)
    <<"of", rest:bytes>> ->
      read_keyword(rest, source, Of, "of", pos, pos + 2, line, room)
    <<"return", rest:bytes>> ->
      read_keyword(rest, source, Return, "return", pos, pos + 6, line, room)
    <<"static", rest:bytes>> ->
      read_keyword(rest, source, Static, "static", pos, pos + 6, line, room)
    <<"switch", rest:bytes>> ->
      read_keyword(rest, source, Switch, "switch", pos, pos + 6, line, room)
    <<"super", rest:bytes>> ->
      read_keyword(rest, source, Super, "super", pos, pos + 5, line, room)
    <<"typeof", rest:bytes>> ->
      read_keyword(rest, source, Typeof, "typeof", pos, pos + 6, line, room)
    <<"throw", rest:bytes>> ->
      read_keyword(rest, source, Throw, "throw", pos, pos + 5, line, room)
    <<"this", rest:bytes>> ->
      read_keyword(rest, source, This, "this", pos, pos + 4, line, room)
    <<"true", rest:bytes>> ->
      read_keyword(rest, source, TrueLiteral, "true", pos, pos + 4, line, room)
    <<"try", rest:bytes>> ->
      read_keyword(rest, source, Try, "try", pos, pos + 3, line, room)
    <<"undefined", rest:bytes>> ->
      read_keyword(
        rest,
        source,
        Undefined,
        "undefined",
        pos,
        pos + 9,
        line,
        room,
      )
    <<"void", rest:bytes>> ->
      read_keyword(rest, source, Void, "void", pos, pos + 4, line, room)
    <<"var", rest:bytes>> ->
      read_keyword(rest, source, Var, "var", pos, pos + 3, line, room)
    <<"while", rest:bytes>> ->
      read_keyword(rest, source, While, "while", pos, pos + 5, line, room)
    <<"with", rest:bytes>> ->
      read_keyword(rest, source, With, "with", pos, pos + 4, line, room)
    <<"yield", rest:bytes>> ->
      read_keyword(rest, source, Yield, "yield", pos, pos + 5, line, room)
    // the letters that start no keyword are spelled out so that the first byte
    // is looked up in a table
    <<"g", rest:bytes>>
    | <<"h", rest:bytes>>
    | <<"j", rest:bytes>>
    | <<"k", rest:bytes>>
    | <<"m", rest:bytes>>
    | <<"p", rest:bytes>>
    | <<"q", rest:bytes>>
    | <<"x", rest:bytes>>
    | <<"z", rest:bytes>>
    | <<"_", rest:bytes>>
    | <<"$", rest:bytes>> -> read_word(rest, source, pos, pos + 1, line, room)
    <<b, rest:bytes>> if b >= 0x61 && b <= 0x7A || b >= 0x41 && b <= 0x5A ->
      read_word(rest, source, pos, pos + 1, line, room)
    <<"0", rest:bytes>> -> read_zero(rest, source, pos, line, room)
    <<d, rest:bytes>> if d >= 0x31 && d <= 0x39 ->
      read_integer(rest, source, pos, pos + 1, line, room)
    <<"#", b, rest:bytes>>
      if b >= 0x61
      && b <= 0x7A
      || b >= 0x41
      && b <= 0x5A
      || b == 0x5F
      || b == 0x24
    -> read_word(rest, source, pos, pos + 2, line, room)
    <<>> -> token(Eof, "", pos, pos, line, Unread(pos, line, source))
    _ -> scan_other(source, pos, line, last_line, room)
  }
}

// a token that ends at `end`, and those after it
fn finish(
  rest: BitArray,
  source: Source,
  kind: TokenKind,
  value: String,
  pos: Int,
  end: Int,
  line: Int,
  room: Int,
) -> Tokens {
  let next = scan_on(rest, source, end, line, room)
  token(kind, value, pos, end, line, next)
}

fn last_mark(
  source: Source,
  kind: TokenKind,
  text: String,
  pos: Int,
  end: Int,
  line: Int,
) -> Tokens {
  token(kind, text, pos, end, line, Unread(end, line, source))
}

// a zero length token that ends the text
fn failure(source: Source, error: LexError, line: Int) -> Tokens {
  let end = bit_array.byte_size(source.bytes)
  token(
    LexFailure(error),
    "",
    error.pos,
    error.pos,
    line,
    Unread(end, line, source),
  )
}

// what the table in scan leaves over, decided a character at a time
fn scan_other(
  source: Source,
  pos: Int,
  line: Int,
  last_line: Int,
  room: Int,
) -> Tokens {
  let rest = drop_start(source.bytes, pos)
  case rest {
    // nbsp u+00a0
    <<0xC2, 0xA0, _:bytes>> -> resume(source, pos + 2, line, last_line, room)
    // u+2028, u+2029 line separators
    <<0xE2, 0x80, 0xA8, _:bytes>> | <<0xE2, 0x80, 0xA9, _:bytes>> ->
      resume(source, pos + 3, line + 1, last_line, room)
    // bom u+feff, u+1680, u+2000..u+200a, u+202f, u+205f, u+3000
    <<0xEF, 0xBB, 0xBF, _:bytes>>
    | <<0xE1, 0x9A, 0x80, _:bytes>>
    | <<0xE2, 0x80, 0xAF, _:bytes>>
    | <<0xE2, 0x81, 0x9F, _:bytes>>
    | <<0xE3, 0x80, 0x80, _:bytes>> ->
      resume(source, pos + 3, line, last_line, room)
    <<0xE2, 0x80, b, _:bytes>> if b >= 0x80 && b <= 0x8A ->
      resume(source, pos + 3, line, last_line, room)

    <<"\\u", _:bytes>> -> read_escaped_word(source, pos, pos, line, room)
    <<"#\\", _:bytes>> -> read_escaped_word(source, pos, pos + 1, line, room)
    // #private name
    <<"#", _:bytes>> ->
      case is_identifier_start(char_at(source.bytes, pos + 1)) {
        True -> {
          let first_end = pos + 1 + char_width_at(source.bytes, pos + 1)
          read_any_word(source, pos, first_end, None, line, room)
        }
        False -> illegal(source, pos, pos + 1, line)
      }
    _ -> {
      let end = pos + char_width_at(source.bytes, pos)
      case is_identifier_start(char_at(source.bytes, pos)) {
        True -> read_any_word(source, pos, end, None, line, room)
        False -> illegal(source, pos, end, line)
      }
    }
  }
}

// lenient: legal in a regex body, so only an error if the parser gets to it
fn illegal(source: Source, start: Int, end: Int, line: Int) -> Tokens {
  let text = unsafe_slice(source.bytes, start, end - start)
  token(Illegal, text, start, end, line, Unread(end, line, source))
}

fn skip_indent(
  rest: BitArray,
  source: Source,
  pos: Int,
  line: Int,
  last_line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<"    ", rest:bytes>> ->
      skip_indent(rest, source, pos + 4, line, last_line, room)
    _ -> scan(rest, source, pos, line, last_line, room)
  }
}

// comments are skipped seven bytes at a time, the most that a small integer
// holds. All of them are ascii and no control character if adding 0x72 takes
// each past 0x7F
fn all_printable(seven: Int) -> Bool {
  int.bitwise_and(seven, 0x80808080808080) == 0
  && int.bitwise_and(seven + 0x72727272727272, 0x80808080808080)
  == 0x80808080808080
}

fn has_no_star(seven: Int) -> Bool {
  let difference = int.bitwise_exclusive_or(seven, 0x2A2A2A2A2A2A2A)
  int.bitwise_and(difference + 0x7F7F7F7F7F7F7F, 0x80808080808080)
  == 0x80808080808080
}

// stops before the line terminator
fn skip_line_comment(
  rest: BitArray,
  source: Source,
  pos: Int,
  line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<seven:size(56), after:bytes>> ->
      case all_printable(seven) {
        True -> skip_line_comment(after, source, pos + 7, line, room)
        False -> skip_to_line_end(rest, source, pos, line, room)
      }
    _ -> skip_to_line_end(rest, source, pos, line, room)
  }
}

fn skip_to_line_end(
  rest: BitArray,
  source: Source,
  pos: Int,
  line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<"\r", _:bytes>>
    | <<"\n", _:bytes>>
    | <<0xE2, 0x80, 0xA8, _:bytes>>
    | <<0xE2, 0x80, 0xA9, _:bytes>> -> scan(rest, source, pos, line, line, room)
    // one byte at a time is for the end of a line and for text that is not
    // ascii, so try the short way again at the next word
    <<" ", rest:bytes>> -> skip_line_comment(rest, source, pos + 1, line, room)
    <<_, rest:bytes>> -> skip_to_line_end(rest, source, pos + 1, line, room)
    _ -> scan(rest, source, pos, line, line, room)
  }
}

fn skip_block_comment(
  rest: BitArray,
  source: Source,
  pos: Int,
  line: Int,
  last_line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<seven:size(56), after:bytes>> ->
      case all_printable(seven) && has_no_star(seven) {
        True ->
          skip_block_comment(after, source, pos + 7, line, last_line, room)
        False -> skip_to_comment_end(rest, source, pos, line, last_line, room)
      }
    _ -> skip_to_comment_end(rest, source, pos, line, last_line, room)
  }
}

fn skip_to_comment_end(
  rest: BitArray,
  source: Source,
  pos: Int,
  line: Int,
  last_line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<"*/", rest:bytes>> -> scan(rest, source, pos + 2, line, last_line, room)
    <<" ", rest:bytes>> ->
      skip_block_comment(rest, source, pos + 1, line, last_line, room)
    <<"\r\n", rest:bytes>> ->
      skip_to_comment_end(rest, source, pos + 2, line + 1, last_line, room)
    <<"\n", rest:bytes>> | <<"\r", rest:bytes>> ->
      skip_to_comment_end(rest, source, pos + 1, line + 1, last_line, room)
    <<0xE2, 0x80, 0xA8, rest:bytes>> | <<0xE2, 0x80, 0xA9, rest:bytes>> ->
      skip_to_comment_end(rest, source, pos + 3, line + 1, last_line, room)
    <<_, rest:bytes>> ->
      skip_to_comment_end(rest, source, pos + 1, line, last_line, room)
    _ -> failure(source, UnterminatedBlockComment(pos), line)
  }
}

// text is a keyword unless the word goes on after it
fn read_keyword(
  rest: BitArray,
  source: Source,
  kind: TokenKind,
  text: String,
  pos: Int,
  end: Int,
  line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<b, _:bytes>>
      if b >= 0x61
      && b <= 0x7A
      || b >= 0x41
      && b <= 0x5A
      || b >= 0x30
      && b <= 0x39
      || b == 0x5F
      || b == 0x24
      || b == 0x5C
      || b >= 0x80
    -> read_word(rest, source, pos, end, line, room)
    _ -> finish(rest, source, kind, text, pos, end, line, room)
  }
}

// The rest of an identifier that is not a keyword, seven bytes at a time like
// the comments. It is written out in one piece because every name comes by here
fn read_word(
  rest: BitArray,
  source: Source,
  start: Int,
  end: Int,
  line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<seven:size(56), after:bytes>> -> {
      let low = int.bitwise_and(seven, 0x7F7F7F7F7F7F7F)
      let lowercase = int.bitwise_or(low, 0x20202020202020)
      // adding what a byte lacks to 0x80 sets its top bit from there on, so the
      // two ends of a range differ for the bytes in it
      let letters =
        int.bitwise_exclusive_or(
          lowercase + 0x1F1F1F1F1F1F1F,
          lowercase + 0x05050505050505,
        )
      let digits =
        int.bitwise_exclusive_or(low + 0x50505050505050, low + 0x46464646464646)
      let not_underscore =
        int.bitwise_exclusive_or(low, 0x5F5F5F5F5F5F5F) + 0x7F7F7F7F7F7F7F
      let not_dollar =
        int.bitwise_exclusive_or(low, 0x24242424242424) + 0x7F7F7F7F7F7F7F
      let neither = int.bitwise_and(not_underscore, not_dollar)
      // the top bit of each byte that is no ascii letter or digit, no _ and no
      // $. Where neither lacks one the byte is no letter or digit
      let marks =
        int.bitwise_or(letters, digits)
        |> int.bitwise_and(0x80808080808080)
        |> int.bitwise_exclusive_or(neither)
        |> int.bitwise_or(seven)
        |> int.bitwise_and(0x80808080808080)
      case marks {
        0 -> read_word(after, source, start, end + 7, line, room)
        _ if marks >= 0x80000000000000 ->
          finish_word(rest, source, start, end, line, room)
        _ if marks >= 0x800000000000 ->
          skip_in_word(rest, source, start, end, line, room, 1)
        _ if marks >= 0x8000000000 ->
          skip_in_word(rest, source, start, end, line, room, 2)
        _ if marks >= 0x80000000 ->
          skip_in_word(rest, source, start, end, line, room, 3)
        _ if marks >= 0x800000 ->
          skip_in_word(rest, source, start, end, line, room, 4)
        _ if marks >= 0x8000 ->
          skip_in_word(rest, source, start, end, line, room, 5)
        _ -> skip_in_word(rest, source, start, end, line, room, 6)
      }
    }
    _ -> read_last_word(rest, source, start, end, line, room)
  }
}

fn skip_in_word(
  rest: BitArray,
  source: Source,
  start: Int,
  end: Int,
  line: Int,
  room: Int,
  count: Int,
) -> Tokens {
  case rest {
    <<_:bytes-size(count), rest:bytes>> ->
      finish_word(rest, source, start, end + count, line, room)
    _ -> read_last_word(rest, source, start, end, line, room)
  }
}

// the same a byte at a time, for the end of the text
fn read_last_word(
  rest: BitArray,
  source: Source,
  start: Int,
  end: Int,
  line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<b, rest:bytes>>
      if b >= 0x61
      && b <= 0x7A
      || b >= 0x41
      && b <= 0x5A
      || b >= 0x30
      && b <= 0x39
      || b == 0x5F
      || b == 0x24
    -> read_last_word(rest, source, start, end + 1, line, room)
    _ -> finish_word(rest, source, start, end, line, room)
  }
}

fn finish_word(
  rest: BitArray,
  source: Source,
  start: Int,
  end: Int,
  line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<b, _:bytes>> if b >= 0x80 || b == 0x5C ->
      read_any_word(source, start, end, None, line, room)
    _ -> {
      let name = text_between(source, start, end)
      finish(rest, source, Identifier, name, start, end, line, room)
    }
  }
}

// A short text is a copy, so a name does not keep the whole source alive. To
// match is quicker than binary_part
fn text_between(source: Source, start: Int, end: Int) -> String {
  let size = end - start
  let assert <<_:bytes-size(start), text:bytes-size(size), _:bytes>> =
    source.bytes
    as "lexer: a token that is not in the text"
  text_of(text)
}

@external(erlang, "gleam_stdlib", "identity")
fn text_of(bytes: BitArray) -> String

// start..backslash_pos is a plain prefix such as #
fn read_escaped_word(
  source: Source,
  start: Int,
  backslash_pos: Int,
  line: Int,
  room: Int,
) -> Tokens {
  let bytes = source.bytes
  case decode_identifier_escape(bytes, backslash_pos, is_start: True) {
    Some(#(first_end, char)) -> {
      let head = unsafe_slice(bytes, start, backslash_pos - start) <> char
      read_any_word(source, start, first_end, Some(head), line, room)
    }
    None -> {
      // spans the escape even when it is out of range, so reading goes on
      // after it
      let end = case scan_unicode_escape(bytes, backslash_pos) {
        Some(escape) -> escape.end
        None -> backslash_pos + 2
      }
      illegal(source, start, end, line)
    }
  }
}

// a word that may have escapes and text that is not ascii. decoded_head
// replaces start..first_end when the head had an escape
fn read_any_word(
  source: Source,
  start: Int,
  first_end: Int,
  decoded_head: Option(String),
  line: Int,
  room: Int,
) -> Tokens {
  let bytes = source.bytes
  let IdentTail(end:, decoded: decoded_tail) =
    scan_identifier_tail(bytes, first_end)
  let #(kind, name, spelling) = case decoded_head, decoded_tail {
    None, None -> {
      let name = unsafe_slice(bytes, start, end - start)
      #(keyword_or_identifier(name), name, Plain)
    }
    _, _ -> {
      let head =
        option.lazy_unwrap(decoded_head, fn() {
          unsafe_slice(bytes, start, first_end - start)
        })
      let tail =
        option.lazy_unwrap(decoded_tail, fn() {
          unsafe_slice(bytes, first_end, end - first_end)
        })
      #(Identifier, head <> tail, Escaped)
    }
  }
  Token(
    kind:,
    value: name,
    pos: start,
    end:,
    line:,
    spelling:,
    rest: resume_on(source, end, line, room),
  )
}

fn decode_identifier_escape(
  bytes: BitArray,
  backslash_pos: Int,
  is_start is_start: Bool,
) -> Option(#(Int, String)) {
  case drop_start(bytes, backslash_pos + 1) {
    <<0x75, _:bytes>> -> {
      use escape <- option.then(valid_unicode_escape(bytes, backslash_pos))
      use char <- option.map(identifier_char(escape.code, is_start))
      #(escape.end, char)
    }
    _ -> None
  }
}

fn identifier_char(code: Int, is_start is_start: Bool) -> Option(String) {
  use <- bool.guard(!validate_identifier_codepoint(code, is_start), None)
  string.utf_codepoint(code)
  |> option.from_result
  |> option.map(fn(codepoint) { string.from_utf_codepoints([codepoint]) })
}

pub fn validate_identifier_codepoint(cp: Int, is_start is_start: Bool) -> Bool {
  case is_start {
    True -> is_identifier_start_code(cp)
    False -> is_identifier_part_code(cp)
  }
}

type IdentTail {
  IdentTail(end: Int, decoded: Option(String))
}

fn scan_identifier_tail(bytes: BitArray, pos: Int) -> IdentTail {
  scan_identifier_tail_loop(bytes, pos, None)
}

// decoded is the tail text so far once an escape has been seen
fn scan_identifier_tail_loop(
  bytes: BitArray,
  pos: Int,
  decoded: Option(String),
) -> IdentTail {
  case skip_identifier_bytes(drop_start(bytes, pos), 0) {
    RunEnd(consumed) -> identifier_tail(bytes, pos, consumed, decoded)
    RunEscape(consumed) -> {
      let backslash_pos = pos + consumed
      case decode_identifier_escape(bytes, backslash_pos, is_start: False) {
        Some(#(next_pos, char)) -> {
          let text =
            option.unwrap(decoded, "")
            <> unsafe_slice(bytes, pos, consumed)
            <> char
          scan_identifier_tail_loop(bytes, next_pos, Some(text))
        }
        None -> identifier_tail(bytes, pos, consumed, decoded)
      }
    }
  }
}

fn identifier_tail(
  bytes: BitArray,
  pos: Int,
  plain_len: Int,
  decoded: Option(String),
) -> IdentTail {
  let decoded =
    option.map(decoded, fn(text) { text <> unsafe_slice(bytes, pos, plain_len) })
  IdentTail(end: pos + plain_len, decoded:)
}

type IdentRun {
  RunEnd(consumed: Int)
  RunEscape(consumed: Int)
}

fn skip_identifier_bytes(rest: BitArray, consumed: Int) -> IdentRun {
  case rest {
    <<b, tail:bytes>>
      if { b >= 0x61 && b <= 0x7A }
      || { b >= 0x41 && b <= 0x5A }
      || { b >= 0x30 && b <= 0x39 }
      || b == 0x5F
      || b == 0x24
    -> skip_identifier_bytes(tail, consumed + 1)
    <<0x5C, _:bytes>> -> RunEscape(consumed)
    // zwnj u+200c, zwj u+200d
    <<0xE2, 0x80, 0x8C, tail:bytes>> | <<0xE2, 0x80, 0x8D, tail:bytes>> ->
      skip_identifier_bytes(tail, consumed + 3)
    <<b, _:bytes>> if b >= 0x80 -> skip_identifier_unicode(rest, consumed)
    _ -> RunEnd(consumed)
  }
}

fn skip_identifier_unicode(rest: BitArray, consumed: Int) -> IdentRun {
  case rest {
    <<c:utf8_codepoint, tail:bytes>> -> {
      let code = string.utf_codepoint_to_int(c)
      case is_id_continue(code) {
        True -> skip_identifier_bytes(tail, consumed + codepoint_width(code))
        False -> RunEnd(consumed)
      }
    }
    _ -> RunEnd(consumed)
  }
}

fn codepoint_width(code: Int) -> Int {
  case code {
    _ if code >= 0x10000 -> 4
    _ if code >= 0x800 -> 3
    _ if code >= 0x80 -> 2
    _ -> 1
  }
}

fn is_identifier_start(ch: String) -> Bool {
  case string.to_utf_codepoints(ch) {
    [c] -> is_identifier_start_code(string.utf_codepoint_to_int(c))
    _ -> False
  }
}

// ascii is decided here because the website build stubs the unicode tables
fn is_identifier_start_code(code: Int) -> Bool {
  digits.is_ascii_alpha_code(code)
  || code == 0x5F
  || code == 0x24
  || { code > 127 && is_id_start(code) }
}

fn is_identifier_part_code(code: Int) -> Bool {
  digits.is_ascii_alnum_code(code)
  || code == 0x5F
  || code == 0x24
  || code == 0x200C
  || code == 0x200D
  || { code > 127 && is_id_continue(code) }
}

@external(erlang, "arc_unicode_ffi", "is_id_start")
fn is_id_start(cp: Int) -> Bool

@external(erlang, "arc_unicode_ffi", "is_id_continue")
fn is_id_continue(cp: Int) -> Bool

fn char_width_at(bytes: BitArray, pos: Int) -> Int {
  case bit_array.slice(bytes, pos, 1) {
    Error(Nil) -> 0
    Ok(<<byte>>) ->
      case byte {
        b if b < 0x80 -> 1
        b if b >= 0xC0 && b < 0xE0 -> 2
        b if b >= 0xE0 && b < 0xF0 -> 3
        b if b >= 0xF0 && b < 0xF8 -> 4
        _ -> 1
      }
    _ -> 0
  }
}

fn char_at(bytes: BitArray, pos: Int) -> String {
  let width = char_width_at(bytes, pos)
  case width {
    0 -> ""
    _ -> unsafe_slice(bytes, pos, width)
  }
}

// most strings are one run of ascii, whose value is their own text
fn read_string(
  rest: BitArray,
  source: Source,
  start: Int,
  pos: Int,
  line: Int,
  quote: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<b, rest:bytes>> if b == quote -> {
      let value = text_between(source, start + 1, pos)
      let end = pos + 1
      finish(rest, source, StringLiteral, value, start, end, line, room)
    }
    <<b, rest:bytes>> if b >= 0x20 && b != 0x5C && b < 0x80 ->
      read_string(rest, source, start, pos + 1, line, quote, room)
    _ ->
      read_long_string(rest, source, start, pos, line, line, quote, Plain, room)
  }
}

// a string with an escape or with text that is not ascii
fn read_long_string(
  rest: BitArray,
  source: Source,
  start: Int,
  pos: Int,
  // where the string starts and where it has got to
  first_line: Int,
  line: Int,
  quote: Int,
  spelling: Spelling,
  room: Int,
) -> Tokens {
  case rest {
    <<b, rest:bytes>> if b == quote -> {
      let value = text_between(source, start + 1, pos)
      let end = pos + 1
      let next = scan_on(rest, source, end, line, room)
      Token(
        kind: StringLiteral,
        value:,
        pos: start,
        end:,
        line: first_line,
        spelling:,
        rest: next,
      )
    }
    // one character after the backslash that stands for itself or a control
    // character
    <<"\\", b, rest:bytes>>
      if b >= 0x20 && b < 0x30 || b > 0x39 && b < 0x80 && b != 0x75 && b != 0x78
    -> {
      let spelling = escaped(spelling)
      read_long_string(
        rest,
        source,
        start,
        pos + 2,
        first_line,
        line,
        quote,
        spelling,
        room,
      )
    }
    <<"\\", _, _:bytes>> ->
      case validate_string_escape(source.bytes, pos) {
        Error(error) -> failure(source, error, line)
        Ok(Escape(end:, newlines:, legacy:)) -> {
          let spelling = case legacy {
            True -> Legacy
            False -> escaped(spelling)
          }
          read_long_string(
            drop_start(source.bytes, end),
            source,
            start,
            end,
            first_line,
            line + newlines,
            quote,
            spelling,
            room,
          )
        }
      }
    <<"\\">> | <<"\n", _:bytes>> | <<"\r", _:bytes>> | <<>> ->
      illegal(source, start, start + 1, first_line)
    <<0xE2, 0x80, 0xA8, rest:bytes>> | <<0xE2, 0x80, 0xA9, rest:bytes>> ->
      read_long_string(
        rest,
        source,
        start,
        pos + 3,
        first_line,
        line + 1,
        quote,
        spelling,
        room,
      )
    <<_, rest:bytes>> ->
      read_long_string(
        rest,
        source,
        start,
        pos + 1,
        first_line,
        line,
        quote,
        spelling,
        room,
      )
    _ -> illegal(source, start, start + 1, first_line)
  }
}

fn escaped(spelling: Spelling) -> Spelling {
  case spelling {
    Legacy -> Legacy
    Plain | Escaped -> Escaped
  }
}

type Escape {
  Escape(end: Int, newlines: Int, legacy: Bool)
}

fn validate_string_escape(
  bytes: BitArray,
  backslash_pos: Int,
) -> Result(Escape, LexError) {
  let pos = backslash_pos + 1
  let escape = fn(len) { Ok(Escape(pos + len, 0, legacy: False)) }
  case drop_start(bytes, pos) {
    // \0 before a digit and \1-\9 are annex b legacy
    <<"0", d, _:bytes>> if d >= 0x30 && d <= 0x39 ->
      Ok(Escape(pos + 1, 0, legacy: True))
    <<d, _:bytes>> if d >= 0x31 && d <= 0x39 ->
      Ok(Escape(pos + 1, 0, legacy: True))

    <<"x", h1, h2, _:bytes>> ->
      case is_hex_byte(h1) && is_hex_byte(h2) {
        True -> escape(3)
        False -> Error(InvalidHexEscapeSequence(backslash_pos))
      }
    <<"x", _:bytes>> -> Error(InvalidHexEscapeSequence(backslash_pos))
    <<"u", _:bytes>> ->
      case valid_unicode_escape(bytes, backslash_pos) {
        Some(UnicodeEscape(end:, ..)) -> Ok(Escape(end, 0, legacy: False))
        None -> Error(InvalidUnicodeEscapeSequence(backslash_pos))
      }

    // line continuations
    <<"\r\n", _:bytes>> -> Ok(Escape(pos + 2, 1, legacy: False))
    <<"\r", _:bytes>> | <<"\n", _:bytes>> ->
      Ok(Escape(pos + 1, 1, legacy: False))
    <<0xE2, 0x80, 0xA8, _:bytes>> | <<0xE2, 0x80, 0xA9, _:bytes>> ->
      Ok(Escape(pos + 3, 1, legacy: False))

    _ -> escape(char_width_at(bytes, pos))
  }
}

type UnicodeEscape {
  UnicodeEscape(code: Int, end: Int)
}

// \uXXXX or \u{X..} syntax only, callers know the u is there
fn scan_unicode_escape(
  bytes: BitArray,
  backslash_pos: Int,
) -> Option(UnicodeEscape) {
  let after_u = backslash_pos + 2
  case drop_start(bytes, after_u) {
    <<0x7B, tail:bytes>> -> {
      let HexRun(digit_count:, value: code) = hex_run(tail, 0, 0)
      case drop_start(tail, digit_count) {
        <<0x7D, _:bytes>> if digit_count > 0 ->
          Some(UnicodeEscape(code:, end: after_u + 1 + digit_count + 1))
        _ -> None
      }
    }
    <<a, b, c, d, _:bytes>> ->
      case hex4_value(a, b, c, d) {
        Some(code) -> Some(UnicodeEscape(code:, end: after_u + 4))
        None -> None
      }
    _ -> None
  }
}

fn valid_unicode_escape(
  bytes: BitArray,
  backslash_pos: Int,
) -> Option(UnicodeEscape) {
  case scan_unicode_escape(bytes, backslash_pos) {
    Some(escape) if escape.code <= 0x10FFFF -> Some(escape)
    Some(_) | None -> None
  }
}

type HexRun {
  HexRun(digit_count: Int, value: Int)
}

fn hex_run(rest: BitArray, len: Int, value: Int) -> HexRun {
  case rest {
    <<b, tail:bytes>> ->
      case digits.hex_value_code(b) {
        Some(digit) -> hex_run(tail, len + 1, value * 16 + digit)
        None -> HexRun(len, value)
      }
    _ -> HexRun(len, value)
  }
}

fn hex4_value(a: Int, b: Int, c: Int, d: Int) -> Option(Int) {
  case
    digits.hex_value_code(a),
    digits.hex_value_code(b),
    digits.hex_value_code(c),
    digits.hex_value_code(d)
  {
    Some(a), Some(b), Some(c), Some(d) ->
      Some({ { a * 16 + b } * 16 + c } * 16 + d)
    _, _, _, _ -> None
  }
}

/// the rest of a template after the } at `pos`, which ends a substitution
pub fn read_template_continuation(
  source: Source,
  pos: Int,
  line: Int,
) -> Tokens {
  let rest = drop_start(source.bytes, pos + 1)
  read_template(rest, source, pos, pos + 1, line, line, tokens_per_read)
}

// an escape is not checked here, because a tagged template may have any
fn read_template(
  rest: BitArray,
  source: Source,
  start: Int,
  pos: Int,
  // where the template starts and where it has got to
  first_line: Int,
  line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<"`", rest:bytes>> -> {
      let end = pos + 1
      let next = scan_on(rest, source, end, line, room)
      token(TemplateLiteral, "", start, end, first_line, next)
    }
    <<"${", rest:bytes>> -> {
      let end = pos + 2
      let next = scan_on(rest, source, end, line, room)
      token(TemplateHead, "", start, end, first_line, next)
    }
    <<"\\`", rest:bytes>> | <<"\\$", rest:bytes>> | <<"\\\\", rest:bytes>> ->
      read_template(rest, source, start, pos + 2, first_line, line, room)
    <<"\r\n", rest:bytes>> ->
      read_template(rest, source, start, pos + 2, first_line, line + 1, room)
    <<"\r", rest:bytes>> | <<"\n", rest:bytes>> ->
      read_template(rest, source, start, pos + 1, first_line, line + 1, room)
    <<0xE2, 0x80, 0xA8, rest:bytes>> | <<0xE2, 0x80, 0xA9, rest:bytes>> ->
      read_template(rest, source, start, pos + 3, first_line, line + 1, room)
    <<_, rest:bytes>> ->
      read_template(rest, source, start, pos + 1, first_line, line, room)
    _ -> illegal(source, start, start + 1, first_line)
  }
}

// `0`, or the start of a longer number
fn read_zero(
  rest: BitArray,
  source: Source,
  start: Int,
  line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<".", rest:bytes>> ->
      read_fraction(rest, source, start, start + 2, line, room)
    <<b, _:bytes>>
      if b >= 0x30
      && b <= 0x39
      || b >= 0x61
      && b <= 0x7A
      || b >= 0x41
      && b <= 0x5A
      || b == 0x5F
      || b == 0x24
      || b == 0x5C
      || b >= 0x80
    -> read_long_number(source, start, line, room)
    _ -> finish(rest, source, Number, "0", start, start + 1, line, room)
  }
}

fn read_integer(
  rest: BitArray,
  source: Source,
  start: Int,
  end: Int,
  line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<b, rest:bytes>> if b >= 0x30 && b <= 0x39 ->
      read_integer(rest, source, start, end + 1, line, room)
    <<".", rest:bytes>> ->
      read_fraction(rest, source, start, end + 1, line, room)
    _ -> finish_number(rest, source, start, end, line, room)
  }
}

fn read_fraction(
  rest: BitArray,
  source: Source,
  start: Int,
  end: Int,
  line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<b, rest:bytes>> if b >= 0x30 && b <= 0x39 ->
      read_fraction(rest, source, start, end + 1, line, room)
    _ -> finish_number(rest, source, start, end, line, room)
  }
}

// the number is done unless a letter, `_`, `$`, `\` or a character that is not
// ascii comes next
fn finish_number(
  rest: BitArray,
  source: Source,
  start: Int,
  end: Int,
  line: Int,
  room: Int,
) -> Tokens {
  case rest {
    <<b, _:bytes>>
      if b >= 0x61
      && b <= 0x7A
      || b >= 0x41
      && b <= 0x5A
      || b == 0x5F
      || b == 0x24
      || b == 0x5C
      || b >= 0x80
    -> read_long_number(source, start, line, room)
    _ -> {
      let text = text_between(source, start, end)
      finish(rest, source, Number, text, start, end, line, room)
    }
  }
}

// every other form: a radix, an exponent, separators, a bigint or an error,
// which spans at least one character so that reading goes on
fn read_long_number(
  source: Source,
  start: Int,
  line: Int,
  room: Int,
) -> Tokens {
  let bytes = source.bytes
  case read_number(bytes, start, drop_start(bytes, start)) {
    Error(error) -> illegal(source, start, int.max(error.pos, start + 1), line)
    Ok(NumberEnd(end:, legacy:)) -> {
      let rest = drop_start(bytes, end)
      case identifier_follows(bytes, rest, end) {
        True -> {
          let end =
            int.max(end + skip_identifier_bytes(rest, 0).consumed, end + 1)
          illegal(source, start, end, line)
        }
        False ->
          Token(
            kind: Number,
            value: unsafe_slice(bytes, start, end - start),
            pos: start,
            end:,
            line:,
            spelling: case legacy {
              True -> Legacy
              False -> Plain
            },
            rest: resume_on(source, end, line, room),
          )
      }
    }
  }
}

fn identifier_follows(bytes: BitArray, rest: BitArray, end: Int) -> Bool {
  case rest {
    <<"\\", _:bytes>> ->
      option.is_some(decode_identifier_escape(bytes, end, is_start: True))
    _ -> is_identifier_start(char_at(bytes, end))
  }
}

type NumberEnd {
  NumberEnd(end: Int, legacy: Bool)
}

fn read_number(
  bytes: BitArray,
  start: Int,
  rest: BitArray,
) -> Result(NumberEnd, LexError) {
  case rest {
    <<"0", letter, tail:bytes>> ->
      case radix_letter(letter) {
        Some(prefix) -> read_radix_number(tail, start, prefix)
        None -> read_decimal_number(bytes, start, rest)
      }
    <<".", tail:bytes>> -> {
      use #(pos, tail) <- result.try(skip_digits(tail, start + 1))
      read_exponent(tail, pos)
    }
    _ -> read_decimal_number(bytes, start, rest)
  }
}

type RadixPrefix {
  RadixPrefix(is_digit: fn(Int) -> Bool, missing_digits: fn(Int) -> LexError)
}

fn radix_letter(letter: Int) -> Option(RadixPrefix) {
  case letter {
    // x X
    0x78 | 0x58 -> Some(RadixPrefix(is_hex_byte, ExpectedHexDigits))
    // o O
    0x6F | 0x4F -> Some(RadixPrefix(is_octal_byte, ExpectedOctalDigits))
    // b B
    0x62 | 0x42 -> Some(RadixPrefix(is_binary_byte, ExpectedBinaryDigits))
    _ -> None
  }
}

fn is_hex_byte(b: Int) -> Bool {
  { b >= 0x30 && b <= 0x39 }
  || { b >= 0x61 && b <= 0x66 }
  || { b >= 0x41 && b <= 0x46 }
}

fn is_octal_byte(b: Int) -> Bool {
  b >= 0x30 && b <= 0x37
}

fn is_binary_byte(b: Int) -> Bool {
  b == 0x30 || b == 0x31
}

fn is_separator_byte(b: Int) -> Bool {
  b == 0x5F
}

fn is_non_octal_digit_byte(b: Int) -> Bool {
  b == 0x38 || b == 0x39
}

fn read_decimal_number(
  bytes: BitArray,
  start: Int,
  rest: BitArray,
) -> Result(NumberEnd, LexError) {
  use #(pos, tail) <- result.try(skip_digits(rest, start))
  let has_leading_zero = byte_at(bytes, start) == 0x30 && pos - start > 1
  use <- bool.guard(
    has_leading_zero && digits_contain(bytes, start, pos, is_separator_byte),
    Error(LeadingNumericSeparator(start)),
  )
  let is_legacy =
    has_leading_zero
    && !digits_contain(bytes, start + 1, pos, is_non_octal_digit_byte)
  use <- bool.guard(
    // takes no fraction or exponent, `01e2` is `01` then `e2` as in v8
    is_legacy,
    case tail {
      <<"n", _:bytes>> -> Error(InvalidBigIntLiteral(start))
      _ -> Ok(NumberEnd(pos, legacy: True))
    },
  )
  use number <- result.map(case tail {
    <<"..", _:bytes>> -> Ok(NumberEnd(pos + 1, legacy: False))
    <<".", tail:bytes>> -> {
      use #(pos, tail) <- result.try(skip_digits(tail, pos + 1))
      read_exponent(tail, pos)
    }
    // `0n`, no other leading zero may be a bigint
    <<"n", _:bytes>> if has_leading_zero -> Error(InvalidBigIntLiteral(start))
    <<"n", _:bytes>> -> Ok(NumberEnd(pos + 1, legacy: False))
    _ -> read_exponent(tail, pos)
  })
  NumberEnd(..number, legacy: has_leading_zero)
}

fn digits_contain(
  bytes: BitArray,
  from: Int,
  to: Int,
  wanted: fn(Int) -> Bool,
) -> Bool {
  from < to
  && {
    wanted(byte_at(bytes, from)) || digits_contain(bytes, from + 1, to, wanted)
  }
}

fn read_exponent(rest: BitArray, pos: Int) -> Result(NumberEnd, LexError) {
  case rest {
    <<e, tail:bytes>> if e == 0x65 || e == 0x45 -> {
      let #(digits_start, tail) = case tail {
        <<"+", after:bytes>> | <<"-", after:bytes>> -> #(pos + 2, after)
        _ -> #(pos + 1, tail)
      }
      use #(end, _) <- result.try(skip_digits(tail, digits_start))
      case end == digits_start {
        True -> Error(ExpectedExponentDigits(pos))
        False -> Ok(NumberEnd(end, legacy: False))
      }
    }
    _ -> Ok(NumberEnd(pos, legacy: False))
  }
}

fn read_radix_number(
  rest: BitArray,
  start: Int,
  prefix: RadixPrefix,
) -> Result(NumberEnd, LexError) {
  let pos = start + 2
  use #(end, tail) <- result.try(skip_digits_loop(
    rest,
    pos,
    pos,
    prev_was_separator: False,
    is_digit: prefix.is_digit,
  ))
  case end == pos, tail {
    True, _ -> Error(prefix.missing_digits(start))
    False, <<"n", _:bytes>> -> Ok(NumberEnd(end + 1, legacy: False))
    False, _ -> Ok(NumberEnd(end, legacy: False))
  }
}

fn skip_digits(rest: BitArray, pos: Int) -> Result(#(Int, BitArray), LexError) {
  skip_digits_loop(
    rest,
    pos,
    pos,
    prev_was_separator: False,
    is_digit: digits.is_decimal_code,
  )
}

fn skip_digits_loop(
  rest: BitArray,
  pos: Int,
  start: Int,
  prev_was_separator prev_was_separator: Bool,
  is_digit is_digit: fn(Int) -> Bool,
) -> Result(#(Int, BitArray), LexError) {
  case rest {
    <<0x5F, tail:bytes>> ->
      case prev_was_separator, pos == start {
        True, _ -> Error(ConsecutiveNumericSeparator(pos))
        False, True -> Error(LeadingNumericSeparator(pos))
        False, False ->
          skip_digits_loop(
            tail,
            pos + 1,
            start,
            prev_was_separator: True,
            is_digit:,
          )
      }
    <<b, tail:bytes>> ->
      case is_digit(b) {
        True ->
          skip_digits_loop(
            tail,
            pos + 1,
            start,
            prev_was_separator: False,
            is_digit:,
          )
        False -> digits_end(rest, pos, prev_was_separator)
      }
    _ -> digits_end(rest, pos, prev_was_separator)
  }
}

fn digits_end(
  rest: BitArray,
  pos: Int,
  prev_was_separator prev_was_separator: Bool,
) -> Result(#(Int, BitArray), LexError) {
  case prev_was_separator {
    True -> Error(TrailingNumericSeparator(pos - 1))
    False -> Ok(#(pos, rest))
  }
}
