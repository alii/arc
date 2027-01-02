//// Takes the types out of TypeScript. They become spaces, so what is left is
//// JavaScript whose every line and column is where it was. Only what has no
//// meaning at run time can go that way: an enum, a namespace with code in it, a
//// parameter property and `import x = ...` are refused, as node refuses them.
////
//// This reads a program to find where its types are, and takes it on trust
//// otherwise. What's wrong in the JavaScript, arc's own parser says later.

import arc/internal/bytes.{drop_start, unsafe_slice}
import gleam/bit_array
import gleam/bool
import gleam/bytes_tree
import gleam/int
import gleam/list
import gleam/result.{try}
import gleam/string

/// what keeps the types in: that it isn't TypeScript, or else that it has
/// something unsupported in it. The snippet is the lines where that is
pub type Problem {
  Problem(unsupported: Bool, message: String, line: Int, snippet: String)
}

pub fn strip(source: String) -> Result(String, Problem) {
  let src = bit_array.from_string(source)
  let start = case src {
    <<"#!", rest:bytes>> -> 2 + line_length(rest, 0)
    _ -> 0
  }
  let p =
    P(
      src:,
      kind: End,
      at: 0,
      end: start,
      newline: False,
      last: 0,
      edits: [],
      no_in: False,
      consequent: False,
      erased: False,
      around: NoFunction,
    )
  case program(scan(p, start)) {
    Ok(p) -> Ok(rebuilt(src, p.edits))
    Error(wrong) -> {
      let assert Wrong(unsupported:, message:, from:, to:) = innermost(wrong)
      let #(line, snippet) = pointed_out(source, from, to)
      Error(Problem(unsupported:, message:, line:, snippet:))
    }
  }
}

// ---------------------------------------------------------------------------
// where the reading is

type Kind {
  /// an identifier or a keyword
  Name(String)
  Private
  Number
  Text
  /// from a ` or the } of a substitution, to the next ${ or else to the end
  Template(ends: Bool)
  Mark(String)
  End
  Bad(message: String)
}

type Edit {
  Blank(from: Int, to: Int)
  /// a character of its own in the place of the one that was there
  Put(from: Int, text: String)
}

type P {
  P(
    src: BitArray,
    // the token that comes next
    kind: Kind,
    at: Int,
    end: Int,
    newline: Bool,
    // where the one before it ended
    last: Int,
    // the last one first. None overlap
    edits: List(Edit),
    // in the head of a for, where `in` is no operator
    no_in: Bool,
    // between the ? and the : of a conditional
    consequent: Bool,
    // the last statement was nothing but types
    erased: Bool,
    around: Around,
  )
}

/// the function that this is in
type Around {
  NoFunction
  PlainFunction
  AsyncFunction
}

type Wrong {
  Wrong(unsupported: Bool, message: String, from: Int, to: Int)
  /// there's no other way to read what it's in
  Final(wrong: Wrong)
}

type Parsed =
  Result(P, Wrong)

fn invalid(p: P, message: String) -> Result(a, Wrong) {
  let message = case p.kind {
    Bad(message:) -> message
    _ -> message
  }
  Error(Wrong(unsupported: False, message:, from: p.at, to: p.end))
}

fn unexpected(p: P) -> Result(a, Wrong) {
  invalid(p, "Expression expected")
}

fn expected(p: P, what: String) -> Result(a, Wrong) {
  let got = case p.kind {
    End -> "<eof>"
    Name(_) -> "ident"
    Number -> "numeric literal"
    Text -> "string literal"
    _ -> unsafe_slice(p.src, p.at, p.end - p.at)
  }
  invalid(p, "Expected '" <> what <> "', got '" <> got <> "'")
}

fn unsupported(message: String, from: Int, to: Int) -> Result(a, Wrong) {
  Error(Wrong(unsupported: True, message:, from:, to:))
}

fn blank(p: P, from: Int, to: Int) -> P {
  case from < to {
    True -> P(..p, edits: [Blank(from:, to:), ..p.edits])
    False -> p
  }
}

fn put(p: P, at: Int, text: String) -> P {
  P(..p, edits: [Put(from: at, text:), ..p.edits])
}

fn without_edits_from(p: P, from: Int) -> P {
  P(..p, edits: list.drop_while(p.edits, fn(edit) { edit.from >= from }))
}

/// the same, outside the head of a for and of a conditional
fn inside(p: P, read: fn(P) -> Parsed) -> Parsed {
  let P(no_in:, consequent:, ..) = p
  use p <- result.map(read(P(..p, no_in: False, consequent: False)))
  P(..p, no_in:, consequent:)
}

fn innermost(wrong: Wrong) -> Wrong {
  case wrong {
    Final(wrong:) -> innermost(wrong)
    Wrong(..) -> wrong
  }
}

fn function_body(p: P, async: Bool) -> Parsed {
  let P(around:, ..) = p
  let inner = case async {
    True -> AsyncFunction
    False -> PlainFunction
  }
  let p = P(..p, around: inner)
  use p <- result.map(case p.kind {
    Mark("{") -> block(p)
    _ -> assignment(p)
  })
  P(..p, around:)
}

// ---------------------------------------------------------------------------
// tokens

fn next(p: P) -> P {
  scan(p, p.end)
}

/// the next token is the one after `from`
fn scan(p: P, from: Int) -> P {
  let Gap(rest:, at:, newline:) = gap(drop_start(p.src, from), from, False)
  let #(kind, length) = token(rest)
  P(..p, kind:, at:, end: at + length, newline:, last: from)
}

type Gap {
  Gap(rest: BitArray, at: Int, newline: Bool)
}

fn gap(rest: BitArray, at: Int, newline: Bool) -> Gap {
  case rest {
    <<" ", more:bytes>>
    | <<"\t", more:bytes>>
    | <<0x0B, more:bytes>>
    | <<0x0C, more:bytes>> -> gap(more, at + 1, newline)
    <<"\n", more:bytes>> | <<"\r", more:bytes>> -> gap(more, at + 1, True)
    <<"//", more:bytes>> -> {
      let length = line_length(more, 0)
      gap(drop_start(more, length), at + 2 + length, newline)
    }
    <<"/*", more:bytes>> -> {
      case comment_length(more, 0, False) {
        // it doesn't end, which is for token to say
        #(0, _) -> Gap(rest:, at:, newline:)
        #(length, breaks) ->
          gap(drop_start(more, length), at + 2 + length, newline || breaks)
      }
    }
    <<0xC2, 0xA0, more:bytes>> -> gap(more, at + 2, newline)
    <<0xE2, 0x80, 0xA8, more:bytes>> | <<0xE2, 0x80, 0xA9, more:bytes>> ->
      gap(more, at + 3, True)
    <<0xE2, 0x80, b, more:bytes>> if b >= 0x80 && b <= 0x8A || b == 0xAF ->
      gap(more, at + 3, newline)
    <<0xEF, 0xBB, 0xBF, more:bytes>>
    | <<0xE2, 0x81, 0x9F, more:bytes>>
    | <<0xE3, 0x80, 0x80, more:bytes>>
    | <<0xE1, 0x9A, 0x80, more:bytes>> -> gap(more, at + 3, newline)
    _ -> Gap(rest:, at:, newline:)
  }
}

fn line_length(rest: BitArray, length: Int) -> Int {
  case rest {
    <<"\n", _:bytes>> | <<"\r", _:bytes>> | <<>> -> length
    <<0xE2, 0x80, 0xA8, _:bytes>> | <<0xE2, 0x80, 0xA9, _:bytes>> -> length
    <<_, more:bytes>> -> line_length(more, length + 1)
    _ -> length
  }
}

fn comment_length(rest: BitArray, length: Int, breaks: Bool) -> #(Int, Bool) {
  case rest {
    <<"*/", _:bytes>> -> #(length + 2, breaks)
    <<"\n", more:bytes>> -> comment_length(more, length + 1, True)
    <<_, more:bytes>> -> comment_length(more, length + 1, breaks)
    _ -> #(0, breaks)
  }
}

fn token(rest: BitArray) -> #(Kind, Int) {
  case rest {
    <<b, _:bytes>>
      if b >= 97
      && b <= 122
      || b >= 65
      && b <= 90
      || b == 0x5F
      || b == 0x24
      || b == 0x5C
      || b >= 0x80
    -> {
      let length = name_length(rest, 0)
      #(Name(unsafe_slice(rest, 0, length)), length)
    }
    <<b, _:bytes>> if b >= 48 && b <= 57 -> #(Number, number_length(rest))
    <<".", b, _:bytes>> if b >= 48 && b <= 57 -> #(Number, number_length(rest))
    <<"\"", more:bytes>> -> text(more, 0x22, 1)
    <<"'", more:bytes>> -> text(more, 0x27, 1)
    <<"`", more:bytes>> -> template_text(more, 1)
    <<"#", more:bytes>> -> #(Private, 1 + name_length(more, 0))
    _ -> mark(rest)
  }
}

fn name_length(rest: BitArray, length: Int) -> Int {
  case rest {
    <<b, more:bytes>>
      if b >= 97
      && b <= 122
      || b >= 65
      && b <= 90
      || b >= 48
      && b <= 57
      || b == 0x5F
      || b == 0x24
    -> name_length(more, length + 1)
    <<"\\u{", more:bytes>> ->
      past_brace(more, digits_length(more, 0), length + 3)
    <<"\\", more:bytes>> -> name_length(more, length + 1)
    <<0xC2, 0xA0, _:bytes>>
    | <<0xEF, 0xBB, 0xBF, _:bytes>>
    | <<0xE2, 0x80, _:bytes>>
    | <<0xE2, 0x81, 0x9F, _:bytes>>
    | <<0xE3, 0x80, 0x80, _:bytes>>
    | <<0xE1, 0x9A, 0x80, _:bytes>> -> length
    <<b, more:bytes>> if b >= 0x80 -> name_length(more, length + 1)
    _ -> length
  }
}

fn past_brace(rest: BitArray, digits: Int, length: Int) -> Int {
  name_length(drop_start(rest, digits + 1), length + digits + 1)
}

fn number_length(rest: BitArray) -> Int {
  case rest {
    <<"0", b, more:bytes>>
      if b == 120 || b == 88 || b == 98 || b == 66 || b == 111 || b == 79
    -> 2 + digits_length(more, 0)
    _ -> decimal_length(rest, 0, False)
  }
}

fn digits_length(rest: BitArray, length: Int) -> Int {
  case rest {
    <<b, more:bytes>>
      if b >= 48
      && b <= 57
      || b >= 97
      && b <= 122
      || b >= 65
      && b <= 90
      || b == 0x5F
    -> digits_length(more, length + 1)
    _ -> length
  }
}

fn decimal_length(rest: BitArray, length: Int, fraction: Bool) -> Int {
  case rest {
    <<b, more:bytes>> if b >= 48 && b <= 57 || b == 0x5F ->
      decimal_length(more, length + 1, fraction)
    <<".", more:bytes>> if !fraction -> decimal_length(more, length + 1, True)
    <<"e+", more:bytes>>
    | <<"e-", more:bytes>>
    | <<"E+", more:bytes>>
    | <<"E-", more:bytes>> -> length + 2 + digits_length(more, 0)
    <<"e", more:bytes>> | <<"E", more:bytes>> | <<"n", more:bytes>> ->
      length + 1 + digits_length(more, 0)
    _ -> length
  }
}

fn text(rest: BitArray, quote: Int, length: Int) -> #(Kind, Int) {
  case rest {
    <<b, _:bytes>> if b == quote -> #(Text, length + 1)
    <<"\\\r\n", more:bytes>> -> text(more, quote, length + 3)
    <<"\\", _, more:bytes>> -> text(more, quote, length + 2)
    <<"\n", _:bytes>> | <<"\r", _:bytes>> | <<>> -> #(
      Bad("Unterminated string constant"),
      length,
    )
    <<_, more:bytes>> -> text(more, quote, length + 1)
    _ -> #(Bad("Unterminated string constant"), length)
  }
}

fn template_text(rest: BitArray, length: Int) -> #(Kind, Int) {
  case rest {
    <<"`", _:bytes>> -> #(Template(ends: True), length + 1)
    <<"${", _:bytes>> -> #(Template(ends: False), length + 2)
    <<"\\", _, more:bytes>> -> template_text(more, length + 2)
    <<_, more:bytes>> -> template_text(more, length + 1)
    _ -> #(Bad("Unterminated template"), length)
  }
}

fn mark(rest: BitArray) -> #(Kind, Int) {
  case rest {
    <<"(", _:bytes>> -> #(Mark("("), 1)
    <<")", _:bytes>> -> #(Mark(")"), 1)
    <<"{", _:bytes>> -> #(Mark("{"), 1)
    <<"}", _:bytes>> -> #(Mark("}"), 1)
    <<"[", _:bytes>> -> #(Mark("["), 1)
    <<"]", _:bytes>> -> #(Mark("]"), 1)
    <<";", _:bytes>> -> #(Mark(";"), 1)
    <<",", _:bytes>> -> #(Mark(","), 1)
    <<":", _:bytes>> -> #(Mark(":"), 1)
    <<"...", _:bytes>> -> #(Mark("..."), 3)
    <<".", _:bytes>> -> #(Mark("."), 1)
    <<"=>", _:bytes>> -> #(Mark("=>"), 2)
    <<"===", _:bytes>> -> #(Mark("==="), 3)
    <<"==", _:bytes>> -> #(Mark("=="), 2)
    <<"=", _:bytes>> -> #(Mark("="), 1)
    <<"?.", b, _:bytes>> if b >= 48 && b <= 57 -> #(Mark("?"), 1)
    <<"?.", _:bytes>> -> #(Mark("?."), 2)
    <<"??=", _:bytes>> -> #(Mark("??="), 3)
    <<"??", _:bytes>> -> #(Mark("??"), 2)
    <<"?", _:bytes>> -> #(Mark("?"), 1)
    <<"!==", _:bytes>> -> #(Mark("!=="), 3)
    <<"!=", _:bytes>> -> #(Mark("!="), 2)
    <<"!", _:bytes>> -> #(Mark("!"), 1)
    <<"++", _:bytes>> -> #(Mark("++"), 2)
    <<"+=", _:bytes>> -> #(Mark("+="), 2)
    <<"+", _:bytes>> -> #(Mark("+"), 1)
    <<"--", _:bytes>> -> #(Mark("--"), 2)
    <<"-=", _:bytes>> -> #(Mark("-="), 2)
    <<"-", _:bytes>> -> #(Mark("-"), 1)
    <<"**=", _:bytes>> -> #(Mark("**="), 3)
    <<"**", _:bytes>> -> #(Mark("**"), 2)
    <<"*=", _:bytes>> -> #(Mark("*="), 2)
    <<"*", _:bytes>> -> #(Mark("*"), 1)
    <<"/=", _:bytes>> -> #(Mark("/="), 2)
    <<"/*", _:bytes>> -> #(Bad("Unterminated block comment"), 2)
    <<"/", _:bytes>> -> #(Mark("/"), 1)
    <<"%=", _:bytes>> -> #(Mark("%="), 2)
    <<"%", _:bytes>> -> #(Mark("%"), 1)
    <<"&&=", _:bytes>> -> #(Mark("&&="), 3)
    <<"&&", _:bytes>> -> #(Mark("&&"), 2)
    <<"&=", _:bytes>> -> #(Mark("&="), 2)
    <<"&", _:bytes>> -> #(Mark("&"), 1)
    <<"||=", _:bytes>> -> #(Mark("||="), 3)
    <<"||", _:bytes>> -> #(Mark("||"), 2)
    <<"|=", _:bytes>> -> #(Mark("|="), 2)
    <<"|", _:bytes>> -> #(Mark("|"), 1)
    <<"^=", _:bytes>> -> #(Mark("^="), 2)
    <<"^", _:bytes>> -> #(Mark("^"), 1)
    <<"~", _:bytes>> -> #(Mark("~"), 1)
    <<"@", _:bytes>> -> #(Mark("@"), 1)
    <<"<<=", _:bytes>> -> #(Mark("<<="), 3)
    <<"<<", _:bytes>> -> #(Mark("<<"), 2)
    <<"<=", _:bytes>> -> #(Mark("<="), 2)
    <<"<", _:bytes>> -> #(Mark("<"), 1)
    <<">>>=", _:bytes>> -> #(Mark(">>>="), 4)
    <<">>>", _:bytes>> -> #(Mark(">>>"), 3)
    <<">>=", _:bytes>> -> #(Mark(">>="), 3)
    <<">>", _:bytes>> -> #(Mark(">>"), 2)
    <<">=", _:bytes>> -> #(Mark(">="), 2)
    <<">", _:bytes>> -> #(Mark(">"), 1)
    <<>> -> #(End, 0)
    _ -> #(Bad("Unexpected character"), 1)
  }
}

/// past a regular expression, whose first slash was read as a division
fn past_regex(p: P) -> Parsed {
  case regex_length(drop_start(p.src, p.at + 1), 1, False) {
    Ok(length) -> Ok(scan(p, p.at + length))
    Error(Nil) ->
      Error(Wrong(False, "Unterminated regexp literal", p.at, p.end))
  }
}

fn regex_length(
  rest: BitArray,
  length: Int,
  in_class: Bool,
) -> Result(Int, Nil) {
  case rest {
    <<"/", more:bytes>> if !in_class -> Ok(name_length(more, length + 1))
    <<"\n", _:bytes>> | <<"\r", _:bytes>> | <<>> -> Error(Nil)
    <<"\\", _, more:bytes>> -> regex_length(more, length + 2, in_class)
    <<"[", more:bytes>> -> regex_length(more, length + 1, True)
    <<"]", more:bytes>> -> regex_length(more, length + 1, False)
    <<_, more:bytes>> -> regex_length(more, length + 1, in_class)
    _ -> Error(Nil)
  }
}

/// past a template, with `substitution` for what is between ${ and }
fn template(p: P, substitution: fn(P) -> Parsed) -> Parsed {
  case p.kind {
    Template(ends: True) -> Ok(next(p))
    Template(ends: False) -> {
      use p <- try(substitution(next(p)))
      use <- bool.lazy_guard(p.kind != Mark("}"), fn() { expected(p, "}") })
      let #(kind, length) = template_text(drop_start(p.src, p.end), 1)
      template(P(..p, kind:, end: p.at + length), substitution)
    }
    _ -> unexpected(p)
  }
}

fn expect(p: P, what: String) -> Parsed {
  case p.kind {
    Mark(mark) if mark == what -> Ok(next(p))
    _ -> expected(p, what)
  }
}

fn expect_name(p: P) -> Parsed {
  case p.kind {
    Name(_) | Private -> Ok(next(p))
    _ -> invalid(p, "Expected ident")
  }
}

fn expect_word(p: P, word: String) -> Parsed {
  case p.kind {
    Name(name) if name == word -> Ok(next(p))
    _ -> expected(p, word)
  }
}

fn expect_text(p: P) -> Parsed {
  case p.kind {
    Text -> Ok(next(p))
    _ -> expected(p, "string literal")
  }
}

fn past_optional(p: P, mark: String) -> P {
  case p.kind {
    Mark(found) if found == mark -> next(p)
    _ -> p
  }
}

// ---------------------------------------------------------------------------
// types, which all go. So they're only read to see where they end, and what is
// between brackets isn't looked at

fn type_(p: P) -> Parsed {
  use p <- try(union(p))
  case p.kind {
    Name("extends") if !p.newline -> {
      use p <- try(union(next(p)))
      use p <- try(expect(p, "?"))
      use p <- try(type_(p))
      use p <- try(expect(p, ":"))
      type_(p)
    }
    _ -> Ok(p)
  }
}

fn union(p: P) -> Parsed {
  use p <- try(type_operand(past_optional(past_optional(p, "|"), "&")))
  case p.kind {
    Mark("|") | Mark("&") -> union(next(p))
    _ -> Ok(p)
  }
}

fn type_operand(p: P) -> Parsed {
  use p <- try(case p.kind {
    Name(word) -> named_type(p, word)
    Text | Number -> Ok(next(p))
    Mark("-") -> type_operand(next(p))
    Template(..) -> template(p, fn(p) { to_closing(p, "}") })
    Mark("{") | Mark("[") -> group(p)
    Mark("(") -> {
      use p <- try(group(p))
      case p.kind {
        Mark("=>") -> type_(next(p))
        _ -> Ok(p)
      }
    }
    Mark("<") | Mark("<<") -> function_type(p)
    End -> invalid(p, "Unexpected eof")
    _ ->
      invalid(
        p,
        "Unexpected token `"
          <> unsafe_slice(p.src, p.at, p.end - p.at)
          <> "`. Expected an identifier, void, yield, null, await, break, a string literal, a numeric literal, true, false, `, -, import, this, typeof, {, [, (",
      )
  })
  indexed(p)
}

fn indexed(p: P) -> Parsed {
  case p.kind {
    Mark("[") if !p.newline -> try(group(p), indexed)
    _ -> Ok(p)
  }
}

fn function_type(p: P) -> Parsed {
  use p <- try(skip_angles(p))
  use <- bool.lazy_guard(p.kind != Mark("("), fn() { expected(p, "(") })
  use p <- try(group(p))
  use p <- try(expect(p, "=>"))
  type_(p)
}

fn named_type(p: P, word: String) -> Parsed {
  let after = next(p)
  case word, after.kind {
    "new", _ -> function_type(after)
    "abstract", Name("new") -> function_type(next(after))
    "typeof", Name(_)
    | "keyof", Name(_)
    | "unique", Name(_)
    | "readonly", Name(_)
    | "keyof", Mark("(")
    | "keyof", Mark("{")
    | "keyof", Mark("[")
    | "readonly", Mark("[")
    | "readonly", Mark("(")
      if !after.newline
    -> type_operand(after)
    "infer", Name(_) -> {
      let p = next(after)
      case p.kind {
        Name("extends") if !p.newline -> union(next(p))
        _ -> Ok(p)
      }
    }
    "asserts", Name(_) if !after.newline -> predicate(next(after))
    "import", Mark("(") -> {
      use p <- try(group(after))
      use p <- try(members_of(p))
      type_arguments(p)
    }
    _, _ -> {
      use p <- try(members_of(after))
      use p <- try(type_arguments(p))
      predicate(p)
    }
  }
}

fn members_of(p: P) -> Parsed {
  case p.kind {
    Mark(".") -> {
      use p <- try(expect_name(next(p)))
      members_of(p)
    }
    _ -> Ok(p)
  }
}

// the rest of `x is T`
fn predicate(p: P) -> Parsed {
  case p.kind {
    Name("is") if !p.newline -> type_(next(p))
    _ -> Ok(p)
  }
}

fn type_arguments(p: P) -> Parsed {
  case p.kind {
    Mark("<") | Mark("<<") if !p.newline -> {
      use p <- try(type_list(scan(p, p.at + 1)))
      closing_angle(p)
    }
    _ -> Ok(p)
  }
}

fn type_list(p: P) -> Parsed {
  use p <- try(type_(p))
  case p.kind {
    Mark(",") -> type_list(next(p))
    _ -> Ok(p)
  }
}

// `>>` closes two
fn closing_angle(p: P) -> Parsed {
  case p.kind {
    Mark(">" <> _) -> Ok(scan(p, p.at + 1))
    _ -> expected(p, ">")
  }
}

fn skip_angles(p: P) -> Parsed {
  case p.kind {
    Mark("<") | Mark("<<") -> to_closing_angle(scan(p, p.at + 1))
    _ -> Ok(p)
  }
}

fn to_closing_angle(p: P) -> Parsed {
  case p.kind {
    Mark(">" <> _) -> closing_angle(p)
    Mark("<") | Mark("<<") -> try(skip_angles(p), to_closing_angle)
    _ -> try(skipped(p), to_closing_angle)
  }
}

/// past the bracket that closes the one that is next
fn group(p: P) -> Parsed {
  let closing = case p.kind {
    Mark("(") -> ")"
    Mark("[") -> "]"
    _ -> "}"
  }
  use p <- result.map(to_closing(next(p), closing))
  next(p)
}

fn to_closing(p: P, closing: String) -> Parsed {
  case p.kind {
    Mark(mark) if mark == closing -> Ok(p)
    _ -> {
      use p <- try(skipped(p))
      to_closing(p, closing)
    }
  }
}

// past one token, or all that is between two brackets
fn skipped(p: P) -> Parsed {
  case p.kind {
    Mark("(") | Mark("[") | Mark("{") -> group(p)
    Mark(")") | Mark("]") | Mark("}") | End | Bad(..) -> unexpected(p)
    Template(..) -> template(p, fn(p) { to_closing(p, "}") })
    _ -> Ok(next(p))
  }
}

/// blanks `: T`, if that is next
fn annotation(p: P) -> Parsed {
  case p.kind {
    Mark(":") -> {
      use after <- result.map(type_(next(p)))
      blank(after, p.at, after.last)
    }
    _ -> Ok(p)
  }
}

/// blanks `<T, U = V>`, if that is next
fn type_parameters(p: P) -> Parsed {
  case p.kind {
    Mark("<") -> {
      use after <- result.map(skip_angles(p))
      blank(after, p.at, after.last)
    }
    _ -> Ok(p)
  }
}

// ---------------------------------------------------------------------------
// expressions. Nothing is built, so precedence doesn't matter

fn expression(p: P) -> Parsed {
  use p <- try(assignment(p))
  case p.kind {
    Mark(",") -> expression(next(p))
    _ -> Ok(p)
  }
}

fn assignment(p: P) -> Parsed {
  case p.kind {
    Mark("(") ->
      case arrow_or_not(p, False) {
        Ok(p) -> Ok(p)
        Error(wrong) -> or_else(wrong, fn() { operation(p) })
      }
    Mark("<") | Mark("<<") -> generic_arrow(p, False)
    Name("yield") -> yield_(next(p))
    Name("async") -> async(p)
    Name(_) -> {
      let after = next(p)
      case after.kind {
        Mark("=>") -> function_body(next(after), False)
        _ -> operation(p)
      }
    }
    _ -> operation(p)
  }
}

fn or_else(wrong: Wrong, read: fn() -> Parsed) -> Parsed {
  case wrong {
    Final(..) -> Error(wrong)
    Wrong(..) -> read()
  }
}

fn final(wrong: Wrong) -> Wrong {
  case wrong {
    Final(..) -> wrong
    Wrong(..) -> Final(wrong:)
  }
}

fn yield_(p: P) -> Parsed {
  case p.kind {
    _ if p.newline -> operators(p)
    Mark("*") -> assignment(next(p))
    _ ->
      case starts_expression(p.kind) {
        True -> assignment(p)
        False -> operators(p)
      }
  }
}

fn async(p: P) -> Parsed {
  let after = next(p)
  let found = case after.kind {
    _ if after.newline -> operation(p)
    Name("function") -> operation(p)
    Name(_) -> {
      let arrow = next(after)
      case arrow.kind {
        Mark("=>") -> function_body(next(arrow), True)
        _ -> operation(p)
      }
    }
    Mark("=>") -> function_body(next(after), False)
    Mark("(") -> arrow_or_not(after, True)
    Mark("<") -> generic_arrow(after, True)
    _ -> operation(p)
  }
  case found, after.kind {
    // it was a call of something that is called async
    Error(wrong), Mark("(") | Error(wrong), Mark("<") ->
      or_else(wrong, fn() { operation(p) })
    _, _ -> found
  }
}

/// what can be parameters up to its end, and then isn't, was an expression or the
/// arguments of a call. Reading it twice would take forever where many are in
/// each other
fn arrow_or_not(p: P, async: Bool) -> Parsed {
  use before <- try(parameters(p))
  let found = case before.kind {
    Mark("=>") | Mark(":") -> arrow(before, async)
    _ -> expected(before, "=>")
  }
  case found {
    Error(Wrong(..)) if before.edits == p.edits && p.end != before.last - 1 ->
      try(postfix(before), operators) |> result.map_error(final)
    _ -> found
  }
}

/// `p` is after the parameters
fn arrow(p: P, async: Bool) -> Parsed {
  let paren = p.last - 1
  use after <- try(case p.kind {
    Mark(":") -> type_(next(p))
    _ -> Ok(p)
  })
  use <- bool.lazy_guard(after.kind != Mark("=>"), fn() {
    expected(after, "=>")
  })
  let typed = p.kind == Mark(":")
  let after = case typed {
    False -> after
    // js has no line break before an arrow
    True ->
      case breaks(p.src, paren, after.at) {
        False -> blank(after, p.at, after.last)
        True ->
          blank(after, paren, after.last - 1)
          |> put(after.last - 1, ")")
      }
  }
  use done <- try(function_body(next(after), async) |> result.map_error(final))
  case typed && p.consequent && done.kind != Mark(":") {
    // the colon was the conditional's
    True -> expected(done, ":")
    False -> Ok(done)
  }
}

fn generic_arrow(p: P, async: Bool) -> Parsed {
  use after <- try(skip_angles(p))
  let found = {
    use after <- try(case breaks(p.src, p.at, after.at) {
      False -> parameters(blank(after, p.at, after.last))
      // nor one before the parameters, after a return or an async
      True ->
        put(after, p.at, "(")
        |> blank(p.at + 1, after.at + 1)
        |> parameters
    })
    arrow(after, async)
  }
  case found {
    Ok(p) -> Ok(p)
    Error(wrong) -> or_else(wrong, fn() { assertion(p) })
  }
}

fn assertion(p: P) -> Parsed {
  use after <- try(type_(scan(p, p.at + 1)))
  use after <- try(closing_angle(after))
  use after <- try(unary(after))
  unsupported(
    "The angle-bracket syntax for type assertions, `<T>expr`, is not supported in type strip mode. Instead, use the 'as' syntax: `expr as T`.",
    p.at,
    after.last,
  )
}

fn operation(p: P) -> Parsed {
  use p <- try(unary(p))
  operators(p)
}

fn operators(p: P) -> Parsed {
  case p.kind {
    Mark("?") -> conditional(p)
    Mark(mark) ->
      case is_binary(mark), is_assignment(mark) {
        True, _ -> operation(next(p))
        False, True -> assignment(next(p))
        False, False -> Ok(p)
      }
    Name("instanceof") -> operation(next(p))
    Name("in") if !p.no_in -> operation(next(p))
    Name("as") if !p.newline -> cast(p)
    Name("satisfies") if !p.newline -> cast(p)
    _ -> Ok(p)
  }
}

fn cast(p: P) -> Parsed {
  let after = next(p)
  use after <- try(case after.kind {
    Name("const") -> Ok(next(after))
    _ -> type_(after)
  })
  operators(case after.newline && continues(after.kind) {
    // the type kept the next line from going on with this one
    True -> blank(put(after, p.at, ";"), p.at + 1, after.last)
    False -> blank(after, p.last, after.last)
  })
}

fn conditional(p: P) -> Parsed {
  let P(no_in:, consequent:, ..) = p
  use p <- try(assignment(P(..next(p), no_in: False, consequent: True)))
  use p <- try(expect(p, ":"))
  assignment(P(..p, no_in:, consequent:))
}

fn is_binary(mark: String) -> Bool {
  case mark {
    "+" | "-" | "*" | "/" | "%" | "**" | "<<" | ">>" | ">>>" -> True
    "<" | ">" | "<=" | ">=" | "==" | "!=" | "===" | "!==" -> True
    "&" | "|" | "^" | "&&" | "||" | "??" -> True
    _ -> False
  }
}

fn is_assignment(mark: String) -> Bool {
  case mark {
    "=" | "+=" | "-=" | "*=" | "/=" | "%=" | "**=" | "<<=" | ">>=" -> True
    ">>>=" | "&=" | "|=" | "^=" | "&&=" | "||=" | "??=" -> True
    _ -> False
  }
}

/// whether a line that starts with this goes on with the one before
fn continues(kind: Kind) -> Bool {
  case kind {
    Mark("(") | Mark("[") | Template(..) -> True
    _ -> False
  }
}

fn starts_expression(kind: Kind) -> Bool {
  case kind {
    Name("in") | Name("instanceof") | Name("as") | Name("satisfies") -> False
    Name(word) -> !is_reserved(word)
    Private | Number | Text | Template(..) -> True
    Mark("(") | Mark("[") | Mark("{") | Mark("+") | Mark("-") -> True
    Mark("~") | Mark("!") | Mark("++") | Mark("--") | Mark("/") -> True
    Mark("/=") | Mark("<") | Mark("@") -> True
    _ -> False
  }
}

/// a word that no expression starts with
fn is_reserved(word: String) -> Bool {
  case word {
    "break" | "case" | "catch" | "const" | "continue" | "debugger" -> True
    "default" | "do" | "else" | "enum" | "export" | "extends" -> True
    "finally" | "for" | "if" | "in" | "instanceof" | "return" -> True
    "switch" | "throw" | "try" | "var" | "while" | "with" -> True
    _ -> False
  }
}

fn unary(p: P) -> Parsed {
  case p.kind {
    Mark("+") | Mark("-") | Mark("~") | Mark("!") | Mark("++") | Mark("--") ->
      unary(next(p))
    Name("typeof") | Name("void") | Name("delete") -> unary(next(p))
    Name("await") -> {
      let after = next(p)
      case starts_expression(after.kind) {
        True if p.around == PlainFunction && !after.newline ->
          invalid(p, "await isn't allowed in non-async function")
        True -> unary(after)
        False -> postfix(after)
      }
    }
    Mark("<") | Mark("<<") -> assertion(p)
    _ -> {
      use p <- try(primary(p))
      postfix(p)
    }
  }
}

fn postfix(p: P) -> Parsed {
  use p <- result.map(subscripts(p))
  case p.kind {
    Mark("++") | Mark("--") if !p.newline -> next(p)
    _ -> p
  }
}

fn primary(p: P) -> Parsed {
  case p.kind {
    Name(word) -> named(p, word)
    Number | Text | Private -> Ok(next(p))
    Template(..) -> template(p, inside(_, expression))
    Mark("/") | Mark("/=") -> past_regex(p)
    Mark("(") -> {
      use p <- inside(p)
      use p <- try(expression(next(p)))
      expect(p, ")")
    }
    Mark("[") -> inside(next(p), elements(_, "]", assignment))
    Mark("{") -> inside(next(p), properties)
    Mark("@") -> try(decorators(p), class)
    _ -> unexpected(p)
  }
}

fn named(p: P, word: String) -> Parsed {
  let after = next(p)
  case word, after.kind {
    "function", _ -> {
      use p <- try(function(p))
      function_body(p, False)
    }
    "async", Name("function") if !after.newline -> {
      use p <- try(function(after))
      function_body(p, True)
    }
    "class", _ -> class(p)
    "new", Mark(".") -> expect_name(next(after))
    "new", _ -> primary(after)
    _, _ ->
      case is_reserved(word) {
        True -> unexpected(p)
        False -> Ok(after)
      }
  }
}

fn subscripts(p: P) -> Parsed {
  case p.kind {
    Mark(".") -> try(expect_name(next(p)), subscripts)
    Mark("(") -> {
      use p <- try(inside(next(p), elements(_, ")", assignment)))
      subscripts(p)
    }
    Mark("[") -> {
      use p <- try(
        inside(p, fn(p) {
          use p <- try(expression(next(p)))
          expect(p, "]")
        }),
      )
      subscripts(p)
    }
    Template(..) -> try(template(p, inside(_, expression)), subscripts)
    Mark("!") if !p.newline -> subscripts(blank(next(p), p.at, p.end))
    Mark("?.") -> {
      let after = next(p)
      case after.kind {
        Name(_) | Private -> subscripts(next(after))
        Mark("<") -> try(blank_type_arguments(after), subscripts)
        _ -> subscripts(after)
      }
    }
    Mark("<") | Mark("<<") ->
      case blank_type_arguments(p) {
        Ok(after) ->
          case follows_type_arguments(after) {
            True -> subscripts(after)
            False -> Ok(p)
          }
        // it's less than
        Error(_not_types) -> Ok(p)
      }
    _ -> Ok(p)
  }
}

fn blank_type_arguments(p: P) -> Parsed {
  use after <- result.map(type_arguments(P(..p, newline: False)))
  blank(after, p.at, after.last)
}

// what typescript goes by, to tell `a<b>(c)` from a comparison
fn follows_type_arguments(p: P) -> Bool {
  case p.kind {
    Mark("(") | Template(..) -> True
    Mark("<") | Mark(">") | Mark("+") | Mark("-") -> False
    Mark(mark) -> p.newline || is_binary(mark) || !starts_expression(Mark(mark))
    _ -> p.newline || !starts_expression(p.kind)
  }
}

/// what is between brackets, with commas
fn elements(p: P, closing: String, element: fn(P) -> Parsed) -> Parsed {
  case p.kind {
    Mark(",") -> elements(next(p), closing, element)
    Mark("...") -> elements(next(p), closing, element)
    Mark(mark) if mark == closing -> Ok(next(p))
    _ -> {
      use p <- try(element(p))
      case p.kind {
        Mark(",") -> elements(next(p), closing, element)
        Mark(mark) if mark == closing -> Ok(next(p))
        _ -> expected(p, ",")
      }
    }
  }
}

fn properties(p: P) -> Parsed {
  use p <- try(case p.kind {
    Mark("}") -> Ok(p)
    Mark("...") -> assignment(next(p))
    _ -> property(p)
  })
  case p.kind {
    Mark(",") -> properties(next(p))
    _ -> expect(p, "}")
  }
}

fn property(p: P) -> Parsed {
  let name = past_method_words(p)
  let async = p.kind == Name("async") && name.at != p.at
  use p <- try(property_name(name))
  case p.kind {
    Mark("(") | Mark("<") -> {
      use p <- try(signature(p))
      function_body(p, async)
    }
    Mark(":") | Mark("=") -> assignment(next(p))
    _ -> Ok(p)
  }
}

// get, set, async and *, if they aren't the name itself
fn past_method_words(p: P) -> P {
  case p.kind {
    Mark("*") -> next(p)
    Name("get") | Name("set") | Name("async") -> {
      let after = next(p)
      case after.kind {
        Mark("*") -> next(after)
        Mark("[") -> after
        Mark(_) -> p
        _ -> after
      }
    }
    _ -> p
  }
}

fn property_name(p: P) -> Parsed {
  case p.kind {
    Name(_) | Text | Number | Private -> Ok(next(p))
    Mark("[") -> {
      use p <- inside(p)
      use p <- try(assignment(next(p)))
      expect(p, "]")
    }
    _ -> unexpected(p)
  }
}

// ---------------------------------------------------------------------------
// functions and classes

/// from the word `function` to where the body starts
fn function(p: P) -> Parsed {
  let p = past_optional(next(p), "*")
  signature(case p.kind {
    Name(_) -> next(p)
    _ -> p
  })
}

fn signature(p: P) -> Parsed {
  use p <- try(type_parameters(p))
  use p <- try(parameters(p))
  annotation(p)
}

fn parameters(p: P) -> Parsed {
  use p <- try(expect(p, "("))
  use p <- inside(p)
  elements(p, ")", parameter)
}

fn parameter(p: P) -> Parsed {
  use p <- try(decorators(p))
  case p.kind {
    Name("this") -> {
      use after <- result.map(case next(p) {
        P(kind: Mark(":"), ..) as colon -> type_(next(colon))
        after -> Ok(after)
      })
      case after.kind {
        Mark(",") -> blank(after, p.at, after.end)
        _ -> blank(after, p.at, after.last)
      }
    }
    Name("public")
    | Name("private")
    | Name("protected")
    | Name("readonly")
    | Name("override") -> {
      let after = next(p)
      case after.kind {
        Name(_) | Mark("{") | Mark("[") -> parameter_property(after)
        _ -> plain_parameter(p)
      }
    }
    _ -> plain_parameter(p)
  }
}

fn parameter_property(p: P) -> Parsed {
  let after = next(p)
  case after.kind {
    Name(_) -> parameter_property(after)
    _ -> {
      use after <- try(plain_parameter(p))
      unsupported(
        "TypeScript parameter property is not supported in strip-only mode",
        p.at,
        after.last,
      )
    }
  }
}

fn plain_parameter(p: P) -> Parsed {
  use p <- try(binding(p))
  use p <- try(annotation(without_mark(p, "?")))
  initializer(p)
}

/// blanks this mark, if it's next
fn without_mark(p: P, mark: String) -> P {
  case p.kind {
    Mark(found) if found == mark -> blank(next(p), p.at, p.end)
    _ -> p
  }
}

fn initializer(p: P) -> Parsed {
  case p.kind {
    Mark("=") -> assignment(next(p))
    _ -> Ok(p)
  }
}

/// a name, or a pattern of them
fn binding(p: P) -> Parsed {
  case p.kind {
    Name(word) ->
      case is_reserved(word) {
        True -> invalid(p, "Expected ident")
        False -> Ok(next(p))
      }
    Mark("[") -> {
      use p <- inside(next(p))
      use p <- elements(p, "]")
      use p <- try(binding(p))
      initializer(p)
    }
    Mark("{") -> {
      use p <- inside(next(p))
      use p <- elements(p, "}")
      use p <- try(property_name(p))
      use p <- try(case p.kind {
        Mark(":") -> binding(next(p))
        _ -> Ok(p)
      })
      initializer(p)
    }
    _ -> invalid(p, "Expected ident")
  }
}

fn decorators(p: P) -> Parsed {
  case p.kind {
    Mark("@") -> {
      let p = next(p)
      use p <- try(case p.kind {
        Mark("(") -> primary(p)
        _ -> try(expect_name(p), members_of)
      })
      use p <- try(case p.kind {
        Mark("<") -> blank_type_arguments(p)
        _ -> Ok(p)
      })
      use p <- try(case p.kind {
        Mark("(") if !p.newline -> inside(next(p), elements(_, ")", assignment))
        _ -> Ok(p)
      })
      decorators(p)
    }
    _ -> Ok(p)
  }
}

fn class(p: P) -> Parsed {
  use p <- try(expect_word(p, "class"))
  let p = case p.kind {
    Name("extends") | Name("implements") -> p
    Name(_) -> next(p)
    _ -> p
  }
  use p <- try(type_parameters(p))
  use p <- try(case p.kind {
    Name("extends") -> {
      use p <- try(primary(next(p)))
      use p <- try(subscripts(p))
      case p.kind {
        Mark("<") -> blank_type_arguments(p)
        _ -> Ok(p)
      }
    }
    _ -> Ok(p)
  })
  use p <- try(case p.kind {
    Name("implements") -> {
      use after <- result.map(type_list(next(p)))
      blank(after, p.at, after.last)
    }
    _ -> Ok(p)
  })
  use p <- try(expect(p, "{"))
  inside(p, members)
}

fn members(p: P) -> Parsed {
  case p.kind {
    Mark("}") -> Ok(next(p))
    Mark(";") -> members(next(p))
    _ -> try(member(p), members)
  }
}

type Modifiers {
  Modifiers(
    // where the first one was that is gone
    gone: Int,
    // and whether any is left
    left: Bool,
    // it says nothing but what the type is
    declares: Bool,
    async: Bool,
  )
}

fn member(start: P) -> Parsed {
  use p <- try(decorators(start))
  let left = p.at != start.at
  let #(p, modifiers) =
    past_modifiers(p, Modifiers(gone: -1, left:, declares: False, async: False))
  let p = case p.kind, modifiers {
    Mark("["), Modifiers(gone:, left: False, ..)
    | Mark("*"), Modifiers(gone:, left: False, ..)
      if gone >= 0
    ->
      without_edits_from(p, gone)
      |> put(gone, ";")
      |> blank(gone + 1, p.last)
    _, _ -> p
  }
  case p.kind {
    // what follows static
    Mark("{") if modifiers.left -> block(p)
    Mark("[") ->
      case is_index_signature(p) {
        True -> {
          use p <- try(group(p))
          use p <- try(annotation(p))
          use p <- result.map(end_of_member(p))
          erase(p, start)
        }
        False -> member_from_name(p, start, modifiers)
      }
    _ -> member_from_name(past_optional(p, "*"), start, modifiers)
  }
}

fn past_modifiers(p: P, so_far: Modifiers) -> #(P, Modifiers) {
  let after = next(p)
  let can_follow = case after.kind {
    Name(_) | Text | Number | Private | Mark("[") | Mark("*") -> True
    Mark("{") -> p.kind == Name("static")
    _ -> False
  }
  let gone = case so_far.gone {
    -1 -> p.at
    at -> at
  }
  case p.kind {
    _ if !can_follow -> #(p, so_far)
    Name("static") | Name("get") | Name("set") ->
      past_modifiers(after, Modifiers(..so_far, left: True))
    _ if after.newline -> #(p, so_far)
    Name("async") ->
      past_modifiers(after, Modifiers(..so_far, left: True, async: True))
    Name("accessor") -> past_modifiers(after, Modifiers(..so_far, left: True))
    Name("public")
    | Name("private")
    | Name("protected")
    | Name("override")
    | Name("readonly") ->
      past_modifiers(blank(after, p.at, p.end), Modifiers(..so_far, gone:))
    Name("declare") | Name("abstract") ->
      past_modifiers(
        blank(after, p.at, p.end),
        Modifiers(..so_far, gone:, declares: True),
      )
    _ -> #(p, so_far)
  }
}

fn is_index_signature(p: P) -> Bool {
  let name = next(p)
  case name.kind {
    Name(_) -> next(name).kind == Mark(":")
    _ -> False
  }
}

fn member_from_name(p: P, start: P, modifiers: Modifiers) -> Parsed {
  use p <- try(property_name(p))
  let p = without_mark(without_mark(p, "?"), "!")
  case p.kind {
    Mark("(") | Mark("<") -> {
      use p <- try(signature(p))
      case p.kind {
        Mark("{") -> function_body(p, modifiers.async)
        // one of several signatures, or an abstract one
        _ -> {
          use p <- result.map(end_of_member(p))
          erase(p, start)
        }
      }
    }
    _ -> {
      use p <- try(annotation(p))
      use p <- try(initializer(p))
      use p <- result.map(end_of_member(p))
      case modifiers.declares {
        True -> erase(p, start)
        False -> p
      }
    }
  }
}

fn end_of_member(p: P) -> Parsed {
  case p.kind {
    Mark(";") -> Ok(next(p))
    Mark("}") -> Ok(p)
    _ if p.newline -> Ok(p)
    _ -> expected(p, ";")
  }
}

/// blanks all from `start` to where `p` is
fn erase(p: P, start: P) -> P {
  let p = P(..without_edits_from(p, start.at), erased: True)
  let needs_end = case p.kind {
    Mark("(") | Mark("[") | Template(..) -> ended_before(start)
    Mark("+") | Mark("-") | Mark("/") | Mark("*") -> ended_before(start)
    _ -> False
  }
  case needs_end {
    True -> put(p, start.at, ";") |> blank(start.at + 1, p.last)
    False -> blank(p, start.at, p.last)
  }
}

// whether what came before could go on
fn ended_before(start: P) -> Bool {
  case drop_start(start.src, start.last - 1) {
    _ if start.last == 0 -> False
    <<";", _:bytes>> | <<"{", _:bytes>> -> False
    _ -> True
  }
}

// ---------------------------------------------------------------------------
// statements

fn program(p: P) -> Parsed {
  case p.kind {
    End -> Ok(p)
    _ -> try(statement(p), program)
  }
}

fn block(p: P) -> Parsed {
  use p <- try(expect(p, "{"))
  use p <- inside(p)
  use p <- result.map(statements(p))
  next(p)
}

// up to the brace that ends them
fn statements(p: P) -> Parsed {
  case p.kind {
    Mark("}") -> Ok(p)
    End -> expected(p, "}")
    _ -> try(statement(p), statements)
  }
}

fn statement(p: P) -> Parsed {
  let p = P(..p, erased: False)
  use after <- result.map(case p.kind {
    Mark("{") -> block(p)
    Mark(";") -> Ok(next(p))
    Mark("@") -> try(decorators(p), statement)
    Name(word) -> worded_statement(p, word)
    _ -> expression_statement(p)
  })
  P(..after, erased: after.erased && is_blank(after, p.at))
}

// statements inside that were erased say nothing about the whole
fn is_blank(p: P, from: Int) -> Bool {
  case p.edits {
    [Blank(from: at, to: _), ..] if at == from -> True
    [Blank(..), Put(from: at, text: ";"), ..] if at == from -> True
    _ -> False
  }
}

/// a statement that something before it needs, like an if
fn body(p: P) -> Parsed {
  use after <- result.map(statement(p))
  case after.erased {
    True ->
      without_edits_from(after, p.at)
      |> put(p.at, ";")
      |> blank(p.at + 1, after.last)
    False -> after
  }
}

fn expression_statement(p: P) -> Parsed {
  use p <- try(expression(p))
  end_of_statement(p)
}

fn end_of_statement(p: P) -> Parsed {
  ended(p, or: "Expected ';', '}' or <eof>")
}

fn end_of_declaration(p: P) -> Parsed {
  ended(p, or: "Expected a semicolon")
}

fn ended(p: P, or message: String) -> Parsed {
  case p.kind {
    Mark(";") -> Ok(next(p))
    Mark("}") | End -> Ok(p)
    _ if p.newline -> Ok(p)
    _ -> invalid(p, message)
  }
}

fn worded_statement(p: P, word: String) -> Parsed {
  let after = next(p)
  case word, after.kind {
    "const", Name("enum") | "enum", Name(_) -> enum(p)
    "var", _ | "const", _ -> declarations(after, end_of_declaration)
    "let", Mark("[") | "let", Mark("{") ->
      declarations(after, end_of_declaration)
    "let", Name(name) | "using", Name(name) ->
      case name {
        "in" | "instanceof" | "of" -> expression_statement(p)
        _ if word == "using" && after.newline -> expression_statement(p)
        _ -> declarations(after, end_of_declaration)
      }
    "await", Name("using") -> {
      let name = next(after)
      case name.kind {
        Name(_) if !name.newline -> declarations(name, end_of_declaration)
        _ -> expression_statement(p)
      }
    }
    "function", _ -> function_statement(p, p, p)
    "async", Name("function") if !after.newline ->
      function_statement(after, p, p)
    "class", _ -> class(p)
    "abstract", Name("class") if !after.newline ->
      class(blank(after, p.at, p.end))
    "if", _ -> {
      use p <- try(in_parens(after))
      use p <- try(body(p))
      case p.kind {
        Name("else") -> body(next(p))
        _ -> Ok(p)
      }
    }
    "while", _ -> try(in_parens(after), body)
    "with", _ ->
      invalid(
        p,
        "The 'with' statement is not supported. All symbols in a 'with' block will have type 'any'.",
      )
    "do", _ -> {
      use p <- try(body(after))
      use p <- try(expect_word(p, "while"))
      use p <- result.map(in_parens(p))
      past_optional(p, ";")
    }
    "for", _ -> for(after)
    "return", _ if p.around == NoFunction -> {
      use after <- try(statement(P(..p, around: PlainFunction)))
      let message = "Return statement is not allowed here"
      Error(Wrong(unsupported: False, message:, from: p.at, to: after.last))
    }
    "return", _ | "throw", _ | "break", _ | "continue", _ | "debugger", _ ->
      case after.kind {
        Mark(";") | Mark("}") | End -> end_of_statement(after)
        _ if after.newline -> Ok(after)
        _ -> expression_statement(after)
      }
    "switch", _ -> {
      use p <- try(in_parens(after))
      use p <- try(expect(p, "{"))
      inside(p, cases)
    }
    "try", _ -> try_statement(after)
    "import", Mark("(") | "import", Mark(".") -> expression_statement(p)
    "import", _ -> import_statement(after, p)
    "export", _ -> export_statement(after, p)
    "type", Name(_) if !after.newline ->
      case next(after).kind {
        Mark("=") | Mark("<") -> type_alias(after, p)
        _ -> expression_statement(p)
      }
    "interface", Name(_) if !after.newline -> interface(after, p)
    "namespace", Name(_) if !after.newline -> namespace(after, p)
    "module", Name(_) | "module", Text if !after.newline ->
      named_module(p, after)
    "declare", Name(declared) if !after.newline -> declare(after, p, declared)
    _, Mark(":") -> body(next(after))
    _, _ -> expression_statement(p)
  }
}

fn in_parens(p: P) -> Parsed {
  use p <- try(expect(p, "("))
  use p <- inside(p)
  use p <- try(expression(p))
  expect(p, ")")
}

fn declarations(p: P, end: fn(P) -> Parsed) -> Parsed {
  use p <- try(binding(p))
  use p <- try(annotation(without_mark(p, "!")))
  use p <- try(initializer(p))
  case p.kind {
    Mark(",") -> declarations(next(p), end)
    _ -> end(p)
  }
}

/// `p` is at the word function, `first` there or at an async before it, and
/// `start` where the statement is
fn function_statement(p: P, first: P, start: P) -> Parsed {
  use p <- try(function(p))
  case p.kind {
    Mark("{") -> function_body(p, first.kind == Name("async"))
    // one of several signatures
    _ -> {
      use p <- result.map(end_of_statement(p))
      erase(p, start)
    }
  }
}

fn for(p: P) -> Parsed {
  let p = case p.kind {
    Name("await") -> next(p)
    _ -> p
  }
  use p <- try(expect(p, "("))
  use p <- try(for_head(p))
  use p <- try(expect(p, ")"))
  body(p)
}

fn for_head(p: P) -> Parsed {
  use p <- inside(p)
  let after = next(p)
  let head = P(..p, no_in: True)
  let declared = fn(p) { declarations(P(..p, no_in: True), Ok) }
  use p <- try(case p.kind, after.kind {
    Mark(";"), _ -> Ok(p)
    Name("var"), _ | Name("const"), _ -> declared(after)
    Name("let"), Mark("[") | Name("let"), Mark("{") -> declared(after)
    Name("let"), Name(name)
    | Name("using"), Name(name)
      if name != "in" && name != "of"
    -> declared(after)
    Name("await"), Name("using") -> declared(next(after))
    _, _ -> expression(head)
  })
  let p = P(..p, no_in: False)
  case p.kind {
    Name("of") | Name("in") -> expression(next(p))
    _ -> {
      use p <- try(expect(p, ";"))
      use p <- try(optional_expression(p, ";"))
      use p <- try(expect(p, ";"))
      optional_expression(p, ")")
    }
  }
}

fn optional_expression(p: P, end: String) -> Parsed {
  case p.kind {
    Mark(mark) if mark == end -> Ok(p)
    _ -> expression(p)
  }
}

fn cases(p: P) -> Parsed {
  case p.kind {
    Mark("}") -> Ok(next(p))
    Name("case") -> {
      use p <- try(expression(next(p)))
      use p <- try(expect(p, ":"))
      cases(p)
    }
    Name("default") -> try(expect(next(p), ":"), cases)
    _ -> try(statement(p), cases)
  }
}

fn try_statement(p: P) -> Parsed {
  use p <- try(block(p))
  use p <- try(case p.kind {
    Name("catch") -> {
      let p = next(p)
      use p <- try(case p.kind {
        Mark("(") -> {
          use p <- try(binding(next(p)))
          use p <- try(annotation(p))
          expect(p, ")")
        }
        _ -> Ok(p)
      })
      block(p)
    }
    _ -> Ok(p)
  })
  case p.kind {
    Name("finally") -> block(next(p))
    _ -> Ok(p)
  }
}

// ---------------------------------------------------------------------------
// what only typescript has

fn type_alias(p: P, start: P) -> Parsed {
  use p <- try(skip_angles(next(p)))
  use p <- try(expect(p, "="))
  use p <- try(type_(p))
  use p <- result.map(end_of_statement(p))
  erase(p, start)
}

fn interface(p: P, start: P) -> Parsed {
  use p <- try(skip_angles(next(p)))
  use p <- try(case p.kind {
    Name("extends") -> type_list(next(p))
    _ -> Ok(p)
  })
  use <- bool.lazy_guard(p.kind != Mark("{"), fn() { expected(p, "{") })
  use p <- result.map(group(p))
  erase(p, start)
}

/// everything in it is types, or it can't be
fn namespace(p: P, start: P) -> Parsed {
  use p <- try(members_of(next(p)))
  use p <- try(expect(p, "{"))
  use #(p, only_types) <- try(only_types(
    P(..p, no_in: False, consequent: False),
    True,
  ))
  case only_types {
    True -> Ok(erase(next(p), start))
    False ->
      unsupported(
        "TypeScript namespace declaration is not supported in strip-only mode",
        start.at,
        p.end,
      )
  }
}

fn only_types(p: P, so_far: Bool) -> Result(#(P, Bool), Wrong) {
  case p.kind {
    Mark("}") -> Ok(#(p, so_far))
    End -> expected(p, "}")
    Mark(";") -> only_types(next(p), so_far)
    _ -> {
      use p <- try(statement(p))
      only_types(p, so_far && p.erased)
    }
  }
}

fn enum(start: P) -> Parsed {
  use p <- try(past_enum(start))
  unsupported(
    "TypeScript enum is not supported in strip-only mode",
    start.at,
    p.last,
  )
}

// from the word enum, or the const before it
fn past_enum(p: P) -> Parsed {
  let p = case p.kind {
    Name("const") -> next(p)
    _ -> p
  }
  use p <- try(expect_name(next(p)))
  use <- bool.lazy_guard(p.kind != Mark("{"), fn() { expected(p, "{") })
  group(p)
}

/// `p` is after the word declare
fn named_module(p: P, name: P) -> Parsed {
  unsupported(
    "`module` keyword is not supported. Use `namespace` instead.",
    p.at,
    name.end,
  )
}

fn declare(p: P, start: P, word: String) -> Parsed {
  let after = next(p)
  case word, after.kind {
    "const", Name("enum") | "enum", Name(_) -> {
      use p <- result.map(past_enum(p))
      erase(p, start)
    }
    "module", Name(_) -> named_module(p, after)
    "namespace", Name(_) | "module", Text | "global", Mark("{") -> {
      use p <- try(case word {
        "global" -> Ok(after)
        _ -> members_of(next(after))
      })
      use p <- try(case p.kind {
        Mark("{") -> group(p)
        _ -> end_of_statement(p)
      })
      Ok(erase(p, start))
    }
    "var", _
    | "let", _
    | "const", _
    | "function", _
    | "async", _
    | "class", _
    | "abstract", _
    | "type", _
    | "interface", _
    | "using", _
    | "import", _
    -> {
      use p <- result.map(statement(p))
      erase(p, start)
    }
    _, _ -> expression_statement(start)
  }
}

/// `p` is after the word import
fn import_statement(p: P, start: P) -> Parsed {
  let after = next(p)
  case p.kind, after.kind {
    Text, _ -> try(attributes(after), end_of_statement)
    Name("type"), Name("from") ->
      case next(after).kind {
        Name("from") | Mark("=") | Mark(",") -> type_import(after, start)
        _ -> value_import(p, start)
      }
    Name("type"), Name(_) | Name("type"), Mark("{") | Name("type"), Mark("*") ->
      type_import(after, start)
    Name("defer"), Mark("*") -> value_import(after, start)
    Name("source"), Name(name) ->
      case name == "from" && next(after).kind != Name("from") {
        True -> value_import(p, start)
        False -> value_import(after, start)
      }
    _, _ -> value_import(p, start)
  }
}

fn type_import(p: P, start: P) -> Parsed {
  use p <- try(case p.kind, next(p) {
    Name(_), P(kind: Mark("="), ..) as equals -> {
      use p <- try(expect_name(next(equals)))
      case p.kind {
        Mark("(") -> group(p)
        _ -> members_of(p)
      }
    }
    _, _ -> {
      use p <- try(import_clause(p))
      from_module(p)
    }
  })
  use p <- result.map(end_of_statement(p))
  erase(p, start)
}

fn value_import(p: P, start: P) -> Parsed {
  case p.kind, next(p) {
    Name(_), P(kind: Mark("="), ..) as equals -> {
      use p <- try(expression(next(equals)))
      unsupported(
        "TypeScript import equals declaration is not supported in strip-only mode",
        start.at,
        p.last,
      )
    }
    _, _ -> {
      use p <- try(import_clause(p))
      use p <- try(from_module(p))
      end_of_statement(p)
    }
  }
}

fn import_clause(p: P) -> Parsed {
  case p.kind {
    Mark("{") -> elements(next(p), "}", specifier)
    Mark("*") -> {
      use p <- try(expect_word(next(p), "as"))
      expect_name(p)
    }
    Name(_) -> {
      let after = next(p)
      case after.kind {
        Mark(",") -> import_clause(next(after))
        _ -> Ok(after)
      }
    }
    _ -> unexpected(p)
  }
}

fn from_module(p: P) -> Parsed {
  use p <- try(expect_word(p, "from"))
  use p <- try(expect_text(p))
  attributes(p)
}

fn attributes(p: P) -> Parsed {
  case p.kind, next(p) {
    Name("with"), P(kind: Mark("{"), ..) as group_start -> group(group_start)
    Name("assert"), P(kind: Mark("{"), ..) as group_start if !p.newline ->
      group(group_start)
    _, _ -> Ok(p)
  }
}

/// one of the names between the braces of an import or an export. A type goes
/// with the comma after it
fn specifier(p: P) -> Parsed {
  case p.kind, is_type_specifier(p) {
    Name(_), True -> {
      use after <- result.map(renamed(next(p)))
      case after.kind {
        Mark(",") -> blank(after, p.at, after.end)
        _ -> blank(after, p.at, after.last)
      }
    }
    _, _ -> renamed(p)
  }
}

// `as` can be a name too
fn is_type_specifier(p: P) -> Bool {
  let second = next(p)
  let third = next(second)
  let is_last = fn(p: P) { p.kind == Mark(",") || p.kind == Mark("}") }
  case p.kind, second.kind, third.kind {
    Name("type"), Name("as"), Name("as") -> !is_last(next(third))
    Name("type"), Name("as"), Name(_) -> False
    Name("type"), Name(_), _ | Name("type"), Text, _ -> True
    _, _, _ -> False
  }
}

fn renamed(p: P) -> Parsed {
  let name = fn(p: P) {
    case p.kind {
      Name(_) | Text -> Ok(next(p))
      _ -> unexpected(p)
    }
  }
  use p <- try(name(p))
  case p.kind {
    Name("as") -> name(next(p))
    _ -> Ok(p)
  }
}

/// `p` is after the word export
fn export_statement(p: P, start: P) -> Parsed {
  let after = next(p)
  case p.kind, after.kind {
    Name("import"), Name(_) -> {
      use p <- try(expression(next(next(after))))
      unsupported(
        "TypeScript import equals declaration is not supported in strip-only mode",
        start.at,
        p.last,
      )
    }
    Mark("{"), _ -> try(elements(after, "}", specifier), exported_from)
    Mark("*"), _ -> {
      use p <- try(case after.kind {
        Name("as") -> renamed(next(after))
        _ -> Ok(after)
      })
      exported_from(p)
    }
    Mark("="), _ -> {
      use p <- try(expression(after))
      unsupported(
        "TypeScript export assignment is not supported in strip-only mode",
        start.at,
        p.last,
      )
    }
    Name("as"), Name("namespace") -> {
      use p <- try(expect_name(next(after)))
      end_of_statement(p)
    }
    Name("type"), Mark("{") | Name("type"), Mark("*") -> {
      use p <- result.map(export_statement(after, start))
      erase(p, start)
    }
    Name("default"), Name(word) ->
      export_default(after, next(after), word, start)
    Name("default"), _ -> try(assignment(after), end_of_statement)
    _, _ -> {
      use p <- result.map(statement(p))
      case p.erased {
        True -> erase(p, start)
        False -> p
      }
    }
  }
}

fn exported_from(p: P) -> Parsed {
  use p <- try(case p.kind {
    Name("from") -> from_module(p)
    _ -> Ok(p)
  })
  end_of_statement(p)
}

fn export_default(p: P, after: P, word: String, start: P) -> Parsed {
  case word, after.kind {
    "interface", Name(_) if !after.newline -> interface(after, start)
    "abstract", Name("class") if !after.newline -> statement(p)
    "class", _ -> class(p)
    "function", _ -> function_statement(p, p, start)
    "async", Name("function") if !after.newline ->
      function_statement(after, p, start)
    _, _ -> try(assignment(p), end_of_statement)
  }
}

// ---------------------------------------------------------------------------
// the text without them

fn rebuilt(src: BitArray, edits: List(Edit)) -> String {
  // from the last one to the first, so what comes before is put in front
  let end = bit_array.byte_size(src)
  let #(at, tree) =
    list.fold(edits, #(end, bytes_tree.new()), fn(state, edit) {
      let #(upto, tree) = state
      let #(to, text) = case edit {
        Blank(from:, to:) -> #(
          to,
          spaces(drop_start(src, from), to - from, <<>>),
        )
        Put(from:, text:) -> #(from + 1, bit_array.from_string(text))
      }
      #(
        edit.from,
        tree
          |> bytes_tree.prepend(slice(src, to, upto))
          |> bytes_tree.prepend(text),
      )
    })
  let assert Ok(text) =
    bytes_tree.prepend(tree, slice(src, 0, at))
    |> bytes_tree.to_bit_array
    |> bit_array.to_string
  text
}

fn slice(src: BitArray, from: Int, to: Int) -> BitArray {
  bit_array.slice(src, from, to - from) |> result.unwrap(<<>>)
}

// as many columns as there were, whether those are counted in bytes or in the
// units of a js string
fn spaces(rest: BitArray, left: Int, so_far: BitArray) -> BitArray {
  case rest {
    _ if left <= 0 -> so_far
    <<b, more:bytes>> if b >= 9 && b <= 13 ->
      spaces(more, left - 1, <<so_far:bits, b>>)
    <<b, more:bytes>> if b < 0x80 -> spaces(more, left - 1, <<so_far:bits, " ">>)
    <<b, _, more:bytes>> if b < 0xE0 ->
      spaces(more, left - 2, <<so_far:bits, 0xC2, 0xA0>>)
    <<a, b, c, more:bytes>> if a < 0xF0 -> {
      let Gap(at: width, ..) = gap(<<a, b, c>>, 0, False)
      let space = case width {
        0 -> <<0xE2, 0x80, 0x82>>
        _ -> <<a, b, c>>
      }
      spaces(more, left - 3, <<so_far:bits, space:bits>>)
    }
    <<_, _, _, _, more:bytes>> ->
      spaces(more, left - 4, <<so_far:bits, 0xEF, 0xBB, 0xBF, " ">>)
    _ -> so_far
  }
}

fn breaks(src: BitArray, from: Int, to: Int) -> Bool {
  case drop_start(src, from) {
    _ if from >= to -> False
    rest -> line_length(rest, 0) < to - from
  }
}

/// the number of the line, and it with what is wrong marked, between the lines
/// around it
fn pointed_out(source: String, from: Int, to: Int) -> #(Int, String) {
  let size = string.byte_size(source)
  let source = case from == size && string.ends_with(source, "\n") {
    True -> string.drop_end(source, 1)
    False -> source
  }
  let lines = string.split(_, "\n")
  let before = lines(unsafe_slice(source, 0, int.min(from, size)))
  let line = list.length(before)
  let wrong = lines(unsafe_slice(source, from, to - from))
  let count = list.length(wrong)
  let #(above, rest) = list.split(lines(source), line - 1)
  let #(shown, below) = list.split(rest, count)
  let above = list.drop(above, line - 2)
  let below = case below {
    ["", ..] -> []
    _ -> list.take(below, 1)
  }
  let snippet = case count {
    _ if from == size -> list.append(above, shown)
    1 -> {
      let margin = list.last(before) |> result.unwrap("") |> width
      let marks = int.max(1, width(string.concat(wrong)))
      let marks = string.repeat(" ", margin) <> string.repeat("^", marks)
      list.flatten([above, shown, [marks], below])
    }
    _ -> {
      let shown =
        list.index_map(shown, fn(text, index) {
          case index == 0 || index == count - 1 {
            True -> "  > " <> text
            False -> "    " <> text
          }
        })
      let around = list.map(_, string.append("    ", _))
      list.flatten([around(above), shown, around(below)])
    }
  }
  let snippet = list.map(snippet, string.replace(_, "\t", "    "))
  #(line, string.join(snippet, "\n"))
}

// in columns of a terminal
fn width(text: String) -> Int {
  use width, char <- list.fold(string.to_utf_codepoints(text), 0)
  case string.utf_codepoint_to_int(char) {
    0x09 -> width + 4
    c if c >= 0x1100 && c <= 0x115F || c >= 0x2E80 && c <= 0xA4CF -> width + 2
    c if c >= 0xAC00 && c <= 0xD7A3 || c >= 0xF900 && c <= 0xFAFF -> width + 2
    c if c >= 0xFF00 && c <= 0xFF60 || c >= 0x1F300 && c <= 0x1FAFF -> width + 2
    _ -> width + 1
  }
}
