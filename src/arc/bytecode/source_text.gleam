//// The text of scripts and modules, which `String(f)` shows for a function of
//// theirs. Most of it is never asked for, so it is kept compressed.

import arc/parser/ast.{type Span}
import gleam/bit_array
import gleam/option.{type Option, None, Some}

/// the text of one script or module. arc_source_text_ffi makes these
pub type SourceText

/// what a unit of code keeps for its functions, each None if it has no use
pub type UnitSource {
  UnitSource(
    /// what the functions left for their first calls compile from
    packed: Option(BitArray),
    /// what `String(f)` takes a function's text from
    text: Option(SourceText),
  )
}

@external(erlang, "arc_source_text_ffi", "keep")
pub fn keep(text: BitArray) -> SourceText

@external(erlang, "arc_source_text_ffi", "size")
fn size(kept: SourceText) -> Int

/// how many bytes a unit keeps
pub fn unit_size(source: UnitSource) -> Int {
  let text = case source.text {
    Some(text) -> size(text)
    None -> 0
  }
  case source.packed {
    Some(packed) -> bit_array.byte_size(packed) + text
    None -> text
  }
}

/// the part that `span` names
pub fn slice(kept: SourceText, span: Span) -> String {
  let start = ast.span_start(span)
  slice_bytes(kept, start, ast.span_end(span) - start)
}

@external(erlang, "arc_source_text_ffi", "slice")
fn slice_bytes(kept: SourceText, start: Int, size: Int) -> String
