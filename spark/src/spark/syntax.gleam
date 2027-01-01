import arc/parser
import gleam/option.{type Option, None, Some}
import gleam/set

/// what a source text is to be
pub type Goal {
  AsScript
  AsModule
  /// the body of a function with these parameters
  AsFunctionBody(parameters: List(String))
}

/// the first thing that makes a source invalid. Nothing is made of a valid one,
/// so the parser lets go of each function as soon as it has read it
pub fn first_error(source: String, goal: Goal) -> Option(parser.ParseError) {
  case goal {
    AsScript ->
      parser.parse_script_lazily(source, compile_now: set.new()) |> error
    AsModule -> parser.parse_module_lazily(source) |> error
    AsFunctionBody(parameters:) ->
      parser.parse_function_body_alone(source, parameters:, lazy: True) |> error
  }
}

fn error(parsed: Result(a, e)) -> Option(e) {
  case parsed {
    Ok(_) -> None
    Error(error) -> Some(error)
  }
}
