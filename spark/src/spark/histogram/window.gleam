//// a histogram that forgets what's old, as node's SlidingWindowHistogram: one
//// histogram for each of the last few stretches of time or of values

import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import spark/histogram.{type Histogram}

pub type Window {
  Window(
    empty: Histogram,
    /// how many stretches it remembers
    size: Int,
    pace: Pace,
    /// by their number, counted from the start
    stretches: Dict(Int, Histogram),
  )
}

pub type Pace {
  /// a new stretch begins every so many nanoseconds
  ByTime(every: Int, origin: Int)
  /// or after so many values, of which the newest has some already
  ByCount(every: Int, newest: Int, has: Int)
}

pub fn reset(window: Window, now: Int) -> Window {
  let pace = case window.pace {
    ByTime(..) as pace -> ByTime(..pace, origin: now)
    ByCount(..) as pace -> ByCount(..pace, newest: 0, has: 0)
  }
  Window(..window, pace:, stretches: dict.new())
}

pub fn record(window: Window, value: Int, now: Int) -> Window {
  let pace = case window.pace {
    ByCount(every:, newest:, has:) if has == every ->
      ByCount(every:, newest: newest + 1, has: 1)
    ByCount(..) as pace -> ByCount(..pace, has: pace.has + 1)
    ByTime(..) as pace -> pace
  }
  let current = newest(pace, now)
  let before = dict.get(window.stretches, current)
  let stretches = case before {
    Ok(_) -> window.stretches
    Error(Nil) -> dict.filter(window.stretches, still_counts(window, current))
  }
  let histogram =
    option.from_result(before)
    |> option.unwrap(window.empty)
    |> histogram.record(value)
  let stretches = dict.insert(stretches, current, histogram)
  Window(..window, pace:, stretches:)
}

fn newest(pace: Pace, now: Int) -> Int {
  case pace {
    ByTime(every:, origin:) -> { now - origin } / every
    ByCount(newest:, ..) -> newest
  }
}

fn still_counts(window: Window, current: Int) -> fn(Int, Histogram) -> Bool {
  fn(stretch, _histogram) { current - stretch < window.size }
}

pub fn snapshot(window: Window, now: Int) -> Histogram {
  let current = newest(window.pace, now)
  dict.filter(window.stretches, still_counts(window, current))
  |> dict.values
  |> list.fold(window.empty, histogram.add)
}

/// None if no histogram can have these options
pub fn new(
  lowest: Int,
  highest: Int,
  figures: Int,
  size: Int,
  every: Int,
  now: Option(Int),
) -> Option(Window) {
  use empty <- option.map(histogram.new(lowest, highest, figures, 0.0, 0))
  let pace = case now {
    Some(origin) -> ByTime(every:, origin:)
    None -> ByCount(every:, newest: 0, has: 0)
  }
  Window(empty:, size: int.max(size, 1), pace:, stretches: dict.new())
}
