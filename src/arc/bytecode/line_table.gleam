/// the source line of each pc of a function, in an eighth of the memory that a
/// tuple of them takes
pub type LineTable

@external(erlang, "arc_line_table_ffi", "from_list")
pub fn from_list(lines: List(Int)) -> LineTable

/// badarg for a pc the function doesn't have
@external(erlang, "arc_line_table_ffi", "at")
pub fn at(pc: Int, lines: LineTable) -> Int
