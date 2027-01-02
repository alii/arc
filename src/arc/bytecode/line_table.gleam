import arc/parser/places.{type Place, type Places}

/// which line and column of the source each op of a function came from
pub type LineTable

/// where the emitter says that some ops came from
pub type Mark {
  Offset(Int)
  /// the first thing after this that is no space or comment
  After(Int)
  /// for what has no better place than its statement
  Line(Int)
}

/// from how many ops share each mark, in order
@external(erlang, "arc_line_table_ffi", "from_runs")
pub fn from_runs(runs: List(#(Int, Mark)), places: Places) -> LineTable

/// for code with no source
@external(erlang, "arc_line_table_ffi", "none")
pub fn none() -> LineTable

/// the first op is 1
@external(erlang, "arc_line_table_ffi", "at")
pub fn at(pc: Int, lines: LineTable) -> Place
