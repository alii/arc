import arc/rt/limits
import arc/rt/utf8
import gleam/bool
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/string

// §22.1.3.19.1 getsubstitution
pub type Segment {
  Literal(text: String)
  Matched
  Before
  After
  Capture(number: Int)
  NamedCapture(name: String)
}

/// for a match with so many captures, `named` if `$<name>` stands for one
pub fn tokenize(
  template: String,
  captures captures: Int,
  named named: Bool,
) -> List(Segment) {
  read_on(template, captures, named, []) |> list.reverse
}

fn read_on(
  template: String,
  captures: Int,
  named: Bool,
  acc: List(Segment),
) -> List(Segment) {
  case utf8.split(template, "$", limits.max_string_bytes) {
    [first, ..escapes] -> read(escapes, captures, named, first, acc)
    [] -> acc
  }
}

// what follows each `$`, except that `$$` has nothing after its first
fn read(
  escapes: List(String),
  captures: Int,
  named: Bool,
  literal: String,
  acc: List(Segment),
) -> List(Segment) {
  case escapes {
    [] -> with_literal(literal, acc)
    ["", after, ..rest] ->
      read(rest, captures, named, literal <> "$" <> after, acc)
    [escape, ..rest] -> {
      let named_group = {
        use <- bool.guard(!named, None)
        group_name(escape, escapes)
      }
      case named_group {
        Some(#(name, after)) -> {
          let acc = [NamedCapture(name), ..with_literal(literal, acc)]
          read_on(after, captures, named, acc)
        }
        None ->
          case segment(escape, captures) {
            Some(#(found, after)) -> {
              let acc = [found, ..with_literal(literal, acc)]
              read(rest, captures, named, after, acc)
            }
            None -> read(rest, captures, named, literal <> "$" <> escape, acc)
          }
      }
    }
  }
}

// the name can have a `$` in it. Gives all that follows, too
fn group_name(
  escape: String,
  escapes: List(String),
) -> Option(#(String, String)) {
  case escape {
    "<" <> _ -> {
      let text = string.join(escapes, "$")
      case utf8.matches(text, ">", all: False) {
        [at, ..] -> {
          let size = string.byte_size(text)
          Some(#(
            utf8.byte_slice(text, 1, at - 1),
            utf8.byte_slice(text, at + 1, size - at - 1),
          ))
        }
        [] -> None
      }
    }
    _ -> None
  }
}

fn with_literal(text: String, acc: List(Segment)) -> List(Segment) {
  case text {
    "" -> acc
    _ -> [Literal(text), ..acc]
  }
}

// what an escape stands for, and the text after it
fn segment(escape: String, captures: Int) -> Option(#(Segment, String)) {
  case escape {
    "&" <> after -> Some(#(Matched, after))
    "`" <> after -> Some(#(Before, after))
    "'" <> after -> Some(#(After, after))
    _ -> {
      use #(one, after) <- option.then(digit(escape))
      let two_digits = {
        use #(two, after) <- option.then(digit(after))
        capture(one * 10 + two, after, captures)
      }
      option.lazy_or(two_digits, fn() { capture(one, after, captures) })
    }
  }
}

fn capture(
  number: Int,
  after: String,
  captures: Int,
) -> Option(#(Segment, String)) {
  case 1 <= number && number <= captures {
    True -> Some(#(Capture(number), after))
    False -> None
  }
}

fn digit(text: String) -> Option(#(Int, String)) {
  case text {
    "0" <> rest -> Some(#(0, rest))
    "1" <> rest -> Some(#(1, rest))
    "2" <> rest -> Some(#(2, rest))
    "3" <> rest -> Some(#(3, rest))
    "4" <> rest -> Some(#(4, rest))
    "5" <> rest -> Some(#(5, rest))
    "6" <> rest -> Some(#(6, rest))
    "7" <> rest -> Some(#(7, rest))
    "8" <> rest -> Some(#(8, rest))
    "9" <> rest -> Some(#(9, rest))
    _ -> None
  }
}
