//// reads .env files by the rules of node's own reader

import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/string

/// each variable that the text sets, by name. The last one of a name counts
pub fn parse(text: String) -> List(#(String, String)) {
  string.replace(text, "\r", "")
  |> trim
  |> read(dict.new())
  |> dict.to_list
  |> list.sort(fn(a, b) { string.compare(a.0, b.0) })
}

fn read(text: String, found: Dict(String, String)) -> Dict(String, String) {
  case text {
    "" -> found
    "\n" <> rest -> read(rest, found)
    "#" <> _ -> read(next_line(text), found)
    _ -> {
      let #(line, rest) = split(text, "\n")
      case string.split_once(line, "="), rest {
        Error(Nil), Some(rest) -> read(trim_start(rest), found)
        Error(Nil), None -> found
        Ok(#(name, _)), _ -> {
          let after = string.drop_start(text, string.length(name) + 1)
          value(trim(name), after, found)
        }
      }
    }
  }
}

// reads on from just after the equals sign
fn value(
  name: String,
  text: String,
  found: Dict(String, String),
) -> Dict(String, String) {
  case text, trim_start(text) {
    "", _ | "\n" <> _, _ -> read(text, dict.insert(found, name, ""))
    _, text if name == "" -> read(text, found)
    _, text -> {
      let name = case name {
        "export " <> name -> trim_start(name)
        _ -> name
      }
      let quote = string.slice(text, 0, 1)
      let inside = string.drop_start(text, 1)
      let is_quoted = list.contains(["\"", "'", "`"], quote)
      case is_quoted, split(inside, quote) {
        True, #(inside, Some(rest)) -> {
          let inside = case quote {
            "\"" -> string.replace(inside, "\\n", "\n")
            _ -> inside
          }
          read(next_line(rest), dict.insert(found, name, inside))
        }
        _, _ -> {
          let #(line, rest) = split(text, "\n")
          let line = case is_quoted {
            True -> line
            False -> trim(split(line, "#").0)
          }
          let rest = option.unwrap(rest, "") |> trim_start
          read(rest, dict.insert(found, name, line))
        }
      }
    }
  }
}

fn split(text: String, at: String) -> #(String, Option(String)) {
  case string.split_once(text, at) {
    Ok(#(before, after)) -> #(before, Some(after))
    Error(Nil) -> #(text, None)
  }
}

fn next_line(text: String) -> String {
  option.unwrap(split(text, "\n").1, "")
}

fn trim(text: String) -> String {
  trim_start(text) |> string.reverse |> trim_start |> string.reverse
}

fn trim_start(text: String) -> String {
  case text {
    " " <> rest | "\t" <> rest | "\n" <> rest -> trim_start(rest)
    _ -> text
  }
}
