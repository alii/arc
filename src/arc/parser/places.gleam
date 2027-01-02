//// Which line and column an offset into a program's text is at

/// where the lines of a text begin
pub type Places

/// a line and a column, both from 1, in one integer. 0 is nowhere
pub type Place =
  Int

pub const nowhere: Place = 0

@external(erlang, "arc_places_ffi", "whole")
pub fn whole(text: BitArray) -> Places

/// for offsets from `from` to `to` only, where `from` is at `line` and `column`
@external(erlang, "arc_places_ffi", "part")
pub fn part(
  text: BitArray,
  from from: Int,
  to to: Int,
  line line: Int,
  column column: Int,
) -> Places

@external(erlang, "arc_places_ffi", "at")
pub fn at(places: Places, offset: Int) -> Place

/// the line alone, for what has no column
pub fn on_line(line: Int) -> Place {
  line * 0x100000000
}

pub fn line(place: Place) -> Int {
  place / 0x100000000
}

/// 0 for a place that is only a line
pub fn column(place: Place) -> Int {
  place % 0x100000000
}
