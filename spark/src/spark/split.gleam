type Option {
  Global
}

/// the pieces of a text between separators. gleam's string.split goes by what
/// a reader takes for one character, so it misses a separator with an accent after
/// it, and loads a megabyte of tables to tell
pub fn at_each(text: String, separator: String) -> List(String) {
  binary_split(text, separator, [Global])
}

@external(erlang, "binary", "split")
fn binary_split(
  text: String,
  on separator: String,
  options options: List(Option),
) -> List(String)
