//// An HDR histogram, as HdrHistogram_c and node's src/histogram.cc have it. A
//// value is counted in one of a fixed number of slots, which get wider as the
//// values grow, so a histogram tells every value to so many figures. Only slots
//// that count something take memory

import gleam/bool
import gleam/dict.{type Dict}
import gleam/float
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

pub const max_int64 = 9_223_372_036_854_775_807

pub type Layout {
  Layout(
    lowest: Int,
    highest: Int,
    figures: Int,
    /// the slots for the smallest values are two to the power of this wide
    unit: Int,
    /// each time values double, there are two to the power of this many slots
    half_bits: Int,
    /// two to the power of half_bits
    half: Int,
    mask: Int,
    slots: Int,
  )
}

/// averages in which a value counts for less the older it is
pub type Smoothing {
  Unsmoothed
  Smoothing(
    alpha: Float,
    threshold: Int,
    /// none before the first value
    averages: Option(Averages),
  )
}

pub type Averages {
  Averages(mean: Float, variance: Float, error_rate: Float)
}

pub type Histogram {
  Histogram(
    layout: Layout,
    counts: Dict(Int, Int),
    total: Int,
    /// the smallest value that isn't 0, or max_int64
    min: Int,
    max: Int,
    /// how many values didn't fit
    exceeds: Int,
    /// how often counts were taken away
    resets: Int,
    /// when record_delta last ran, or 0
    last: Int,
    smoothing: Smoothing,
    /// these two only come from an import, and only an export shows them
    offset: Int,
    ratio: Float,
  )
}

@external(erlang, "math", "log")
pub fn log(x: Float) -> Float

@external(erlang, "math", "exp")
pub fn exp(x: Float) -> Float

@external(erlang, "math", "sqrt")
pub fn sqrt(x: Float) -> Float

@external(erlang, "math", "pow")
fn pow(base: Float, exponent: Float) -> Float

/// sorts by slot
@external(erlang, "lists", "sort")
fn sort(counts: List(#(Int, Int))) -> List(#(Int, Int))

fn layout(lowest: Int, highest: Int, figures: Int) -> Option(Layout) {
  use <- bool.guard(
    lowest < 1 || figures < 1 || figures > 5 || lowest > highest / 2,
    None,
  )
  let half_bits = case figures {
    1 -> 4
    2 -> 7
    3 -> 10
    4 -> 14
    _ -> 17
  }
  let unit = float.truncate(log(int.to_float(lowest)) /. log(2.0))
  use <- bool.guard(unit + half_bits > 61, None)
  let half = int.bitwise_shift_left(1, half_bits)
  let first_too_large = int.bitwise_shift_left(half * 2, unit)
  Some(Layout(
    lowest:,
    highest:,
    figures:,
    unit:,
    half_bits:,
    half:,
    mask: int.bitwise_shift_left(half * 2 - 1, unit),
    slots: { doublings(first_too_large, highest, 1) + 1 } * half,
  ))
}

fn doublings(too_large: Int, highest: Int, count: Int) -> Int {
  use <- bool.guard(too_large > highest, count)
  use <- bool.guard(too_large > max_int64 / 2, count + 1)
  doublings(too_large * 2, highest, count + 1)
}

/// None if no histogram can have these options. Without a `half_life` it has no
/// averages
pub fn new(
  lowest: Int,
  highest: Int,
  figures: Int,
  half_life: Float,
  threshold: Int,
) -> Option(Histogram) {
  use layout <- option.map(layout(lowest, highest, figures))
  let smoothing = case half_life >. 0.0 {
    True -> {
      let alpha = 1.0 -. exp(float.negate(log(2.0)) /. half_life)
      Smoothing(alpha:, threshold:, averages: None)
    }
    False -> Unsmoothed
  }
  Histogram(..empty(layout), smoothing:)
}

fn empty(layout: Layout) -> Histogram {
  Histogram(
    layout:,
    counts: dict.new(),
    total: 0,
    min: max_int64,
    max: 0,
    exceeds: 0,
    resets: 0,
    last: 0,
    smoothing: Unsmoothed,
    offset: 0,
    ratio: 1.0,
  )
}

// ---- slots ----

fn bit_length(n: Int) -> Int {
  let #(n, bits) = narrow(n, 0, 32)
  let #(n, bits) = narrow(n, bits, 16)
  let #(n, bits) = narrow(n, bits, 8)
  let #(n, bits) = narrow(n, bits, 4)
  let #(n, bits) = narrow(n, bits, 2)
  let #(n, bits) = narrow(n, bits, 1)
  bits + n
}

fn narrow(n: Int, bits: Int, by: Int) -> #(Int, Int) {
  case int.bitwise_shift_right(n, by) {
    0 -> #(n, bits)
    left -> #(left, bits + by)
  }
}

// how many times the values had to double, and which slot after that it is
fn bucket(layout: Layout, value: Int) -> #(Int, Int) {
  let bucket =
    bit_length(int.bitwise_or(value, layout.mask))
    - layout.unit
    - layout.half_bits
    - 1
  #(bucket, int.bitwise_shift_right(value, bucket + layout.unit))
}

fn slot_of(layout: Layout, value: Int) -> Int {
  let #(bucket, within) = bucket(layout, value)
  int.bitwise_shift_left(bucket + 1, layout.half_bits) + within - layout.half
}

/// the smallest value that belongs in a slot
pub fn value_at(layout: Layout, slot: Int) -> Int {
  let bucket = int.bitwise_shift_right(slot, layout.half_bits) - 1
  let within = int.bitwise_and(slot, layout.half - 1)
  case bucket < 0 {
    True -> int.bitwise_shift_left(within, layout.unit)
    False -> int.bitwise_shift_left(within + layout.half, bucket + layout.unit)
  }
}

fn lowest_like(layout: Layout, value: Int) -> Int {
  let #(bucket, within) = bucket(layout, value)
  int.bitwise_shift_left(within, bucket + layout.unit)
}

/// how many values share a slot with this one
pub fn width_at(layout: Layout, value: Int) -> Int {
  let #(bucket, _within) = bucket(layout, value)
  int.bitwise_shift_left(1, bucket + layout.unit)
}

fn highest_like(layout: Layout, value: Int) -> Int {
  let next = lowest_like(layout, value) + width_at(layout, value)
  int.min(next - 1, max_int64)
}

/// the value in the middle of a slot
pub fn middle_of(layout: Layout, slot: Int) -> Int {
  let value = value_at(layout, slot)
  value + width_at(layout, value) / 2
}

// where a value goes, if there's a place for it
fn place(layout: Layout, value: Int) -> Option(Int) {
  use <- bool.guard(value < 0 || value > layout.highest, None)
  let slot = slot_of(layout, value)
  case slot < layout.slots {
    True -> Some(slot)
    False -> None
  }
}

/// the slots that count something and their counts, by value
pub fn recorded(histogram: Histogram) -> List(#(Int, Int)) {
  sort(dict.to_list(histogram.counts))
}

// ---- changes ----

fn count(histogram: Histogram, slot: Int, value: Int, times: Int) -> Histogram {
  let counts = histogram.counts
  let before = dict.get(counts, slot) |> result.unwrap(0)
  Histogram(
    ..histogram,
    counts: dict.insert(counts, slot, before + times),
    total: histogram.total + times,
    min: case value {
      0 -> histogram.min
      _ -> int.min(value, histogram.min)
    },
    max: int.max(value, histogram.max),
  )
}

fn smoothed(histogram: Histogram, value: Int) -> Histogram {
  case histogram.smoothing {
    Unsmoothed -> histogram
    Smoothing(alpha:, threshold:, averages:) -> {
      let error = case threshold > 0 && value > threshold {
        True -> 1.0
        False -> 0.0
      }
      let value = int.to_float(value)
      let averages = case averages {
        None -> Averages(mean: value, variance: 0.0, error_rate: error)
        Some(Averages(mean:, variance:, error_rate:)) -> {
          let difference = value -. mean
          Averages(
            mean: mean +. alpha *. difference,
            variance: { 1.0 -. alpha }
              *. { variance +. alpha *. difference *. difference },
            error_rate: error_rate +. alpha *. { error -. error_rate },
          )
        }
      }
      let smoothing = Smoothing(alpha:, threshold:, averages: Some(averages))
      Histogram(..histogram, smoothing:)
    }
  }
}

pub fn record(histogram: Histogram, value: Int) -> Histogram {
  case place(histogram.layout, value) {
    Some(slot) -> count(histogram, slot, value, 1) |> smoothed(value)
    None -> Histogram(..histogram, exceeds: histogram.exceeds + 1)
  }
}

/// records how long ago it last did, both in nanoseconds
pub fn record_delta(histogram: Histogram, now: Int) -> Histogram {
  case histogram.last {
    0 -> histogram
    last -> record(histogram, now - last)
  }
  |> fn(histogram) { Histogram(..histogram, last: now) }
}

/// records a value, and the ones that should have come before it every
/// `interval` but couldn't, as whatever took so long kept them away
pub fn record_corrected(
  histogram: Histogram,
  value: Int,
  interval: Int,
) -> Histogram {
  case place(histogram.layout, value) {
    Some(slot) ->
      count(histogram, slot, value, 1)
      |> record_missing(value - interval, interval)
      |> smoothed(value)
    None -> Histogram(..histogram, exceeds: histogram.exceeds + 1)
  }
}

fn record_missing(
  histogram: Histogram,
  value: Int,
  interval: Int,
) -> Histogram {
  use <- bool.guard(value < interval, histogram)
  count(histogram, slot_of(histogram.layout, value), value, 1)
  |> record_missing(value - interval, interval)
}

pub fn reset(histogram: Histogram) -> Histogram {
  let Histogram(layout:, smoothing:, offset:, ratio:, resets:, ..) = histogram
  let smoothing = case smoothing {
    Unsmoothed -> Unsmoothed
    Smoothing(..) -> Smoothing(..smoothing, averages: None)
  }
  Histogram(..empty(layout), smoothing:, offset:, ratio:, resets: resets + 1)
}

pub fn add(histogram: Histogram, other: Histogram) -> Histogram {
  let histogram =
    Histogram(
      ..histogram,
      exceeds: histogram.exceeds + other.exceeds,
      last: int.max(histogram.last, other.last),
    )
  use histogram, slot, times <- dict.fold(other.counts, histogram)
  let value = value_at(other.layout, slot)
  case place(histogram.layout, value) {
    Some(slot) -> count(histogram, slot, value, times)
    None -> histogram
  }
}

pub fn subtract(histogram: Histogram, other: Histogram) -> Histogram {
  let counts = {
    use counts, slot, times <- dict.fold(other.counts, histogram.counts)
    case dict.get(counts, slot) {
      Ok(before) if before > times -> dict.insert(counts, slot, before - times)
      Ok(_) -> dict.delete(counts, slot)
      Error(Nil) -> counts
    }
  }
  Histogram(
    ..histogram,
    counts:,
    resets: histogram.resets + 1,
    exceeds: int.max(histogram.exceeds - other.exceeds, 0),
  )
  |> recounted
}

/// works out from the counts what else a histogram says about them
pub fn recounted(histogram: Histogram) -> Histogram {
  let layout = histogram.layout
  let #(total, first, last) = {
    use #(total, first, last), slot, times <- dict.fold(histogram.counts, #(
      0,
      None,
      -1,
    ))
    let first = case slot {
      0 -> first
      _ -> Some(int.min(slot, option.unwrap(first, slot)))
    }
    #(total + times, first, int.max(slot, last))
  }
  Histogram(
    ..histogram,
    total:,
    min: option.map(first, value_at(layout, _)) |> option.unwrap(max_int64),
    max: case last {
      -1 -> 0
      _ -> highest_like(layout, value_at(layout, last))
    },
  )
}

pub type DiffError {
  Incompatible
  WasReset
  NotEarlier
}

/// what was recorded since `other`, an earlier state of the same histogram
pub fn diff(
  histogram: Histogram,
  other: Histogram,
) -> Result(Histogram, DiffError) {
  let Histogram(layout:, offset:, ratio:, ..) = histogram
  use <- bool.guard(
    layout != other.layout || offset != other.offset,
    Error(Incompatible),
  )
  use <- bool.guard(histogram.resets != other.resets, Error(WasReset))
  use <- bool.guard(histogram.exceeds < other.exceeds, Error(NotEarlier))
  let counts = {
    use counts, #(slot, times) <- list.try_fold(
      dict.to_list(other.counts),
      histogram.counts,
    )
    case dict.get(counts, slot) {
      Ok(before) if before == times -> Ok(dict.delete(counts, slot))
      Ok(before) if before > times ->
        Ok(dict.insert(counts, slot, before - times))
      Ok(_) | Error(Nil) -> Error(NotEarlier)
    }
  }
  use counts <- result.map(counts)
  let exceeds = histogram.exceeds - other.exceeds
  Histogram(..empty(layout), counts:, exceeds:, offset:, ratio:) |> recounted
}

// ---- answers ----

pub fn smallest(histogram: Histogram) -> Int {
  case dict.has_key(histogram.counts, 0), histogram.min {
    True, _ -> 0
    False, min if min == max_int64 -> min
    False, min -> lowest_like(histogram.layout, min)
  }
}

pub fn largest(histogram: Histogram) -> Int {
  case histogram.max {
    0 -> 0
    max -> highest_like(histogram.layout, max)
  }
}

pub fn count_at(histogram: Histogram, value: Int) -> Int {
  use <- bool.guard(value < 0, 0)
  dict.get(histogram.counts, slot_of(histogram.layout, value))
  |> result.unwrap(0)
}

/// what share of the values isn't above this one
pub fn share_up_to(histogram: Histogram, value: Int) -> Float {
  use <- bool.guard(histogram.total == 0, 0.0)
  let last = slot_of(histogram.layout, int.max(value, 0))
  let count = {
    use count, slot, times <- dict.fold(histogram.counts, 0)
    case slot <= last {
      True -> count + times
      False -> count
    }
  }
  int.to_float(count) /. int.to_float(histogram.total)
}

fn target(histogram: Histogram, percentile: Float) -> Int {
  let share = float.min(percentile, 100.0) /. 100.0
  float.truncate(share *. int.to_float(histogram.total) +. 0.5) |> int.max(1)
}

pub fn percentile(histogram: Histogram, percentile: Float) -> Int {
  let layout = histogram.layout
  let value =
    reached(recorded(histogram), target(histogram, percentile), 0)
    |> option.map(value_at(layout, _))
    |> option.unwrap(0)
  case percentile == 0.0 {
    True -> value
    False -> highest_like(layout, value)
  }
}

fn reached(slots: List(#(Int, Int)), target: Int, count: Int) -> Option(Int) {
  case slots {
    [] -> None
    [#(slot, times), ..] if count + times >= target -> Some(slot)
    [#(_slot, times), ..rest] -> reached(rest, target, count + times)
  }
}

/// the same for several, in ascending order
pub fn percentiles_at(
  histogram: Histogram,
  percentiles: List(Float),
) -> List(Int) {
  let targets = list.map(percentiles, target(histogram, _))
  reach_each(histogram.layout, recorded(histogram), targets, 0, [])
}

fn reach_each(
  layout: Layout,
  slots: List(#(Int, Int)),
  targets: List(Int),
  count: Int,
  values: List(Int),
) -> List(Int) {
  case targets, slots {
    [], _ -> list.reverse(values)
    // an empty histogram reaches none of them, and node then gives the count
    // that it looked for
    [target, ..rest], [] ->
      reach_each(layout, [], rest, count, [target, ..values])
    [target, ..rest], [#(slot, times), ..] if count + times >= target -> {
      let value = highest_like(layout, value_at(layout, slot))
      reach_each(layout, slots, rest, count, [value, ..values])
    }
    _, [#(_slot, times), ..slots] ->
      reach_each(layout, slots, targets, count + times, values)
  }
}

/// percentiles and their values, closer together the nearer they are to 100
pub fn percentiles(histogram: Histogram) -> List(#(Float, Int)) {
  step_percentiles(histogram, recorded(histogram), 0, 0.0, 0, [])
}

fn step_percentiles(
  histogram: Histogram,
  slots: List(#(Int, Int)),
  count: Int,
  next: Float,
  value: Int,
  found: List(#(Float, Int)),
) -> List(#(Float, Int)) {
  case slots {
    [] -> list.reverse([#(100.0, value), ..found])
    [#(slot, times), ..rest] -> {
      let value = value_at(histogram.layout, slot)
      let reached = count + times
      let current =
        100.0 *. int.to_float(reached) /. int.to_float(histogram.total)
      case next <=. current {
        False -> step_percentiles(histogram, rest, reached, next, value, found)
        True -> {
          let found = [#(next, value), ..found]
          let halvings = log(100.0 /. { 100.0 -. next }) /. log(2.0)
          let ticks = pow(2.0, int.to_float(float.truncate(halvings) + 1))
          let next = next +. 100.0 /. int.to_float(float.truncate(ticks))
          // the last slot only gives one of these
          let slots = case rest {
            [] -> []
            _ -> slots
          }
          step_percentiles(histogram, slots, count, next, value, found)
        }
      }
    }
  }
}

pub type Steps {
  /// each as wide as the first
  Linear
  /// each so many times as wide as the one before
  Growing(by: Int)
}

/// the counts again in other steps, each with the last value it got to
pub fn steps(
  histogram: Histogram,
  first: Int,
  how: Steps,
) -> List(#(Int, Int)) {
  let #(level, level_start) = case how {
    Growing(by:) if by > max_int64 -> #(max_int64, max_int64)
    Growing(_) | Linear -> #(first, lowest_like(histogram.layout, first))
  }
  let walk = Walk(histogram:, how:, first:)
  walk_steps(walk, -1, 0, 0, 0, level, level_start, [])
}

type Walk {
  Walk(histogram: Histogram, how: Steps, first: Int)
}

fn walk_steps(
  walk: Walk,
  slot: Int,
  value: Int,
  seen: Int,
  added: Int,
  level: Int,
  level_start: Int,
  found: List(#(Int, Int)),
) -> List(#(Int, Int)) {
  let Histogram(layout:, counts:, total:, ..) = walk.histogram
  let is_more =
    added > 0
    || seen < total
    || slot < layout.slots
    && int.min(value_at(layout, slot + 1), max_int64) > level_start
  use <- bool.lazy_guard(!is_more, fn() { list.reverse(found) })
  case value >= level_start {
    True -> {
      let found = [#(value, added), ..found]
      let next = case walk.how {
        Linear -> level + walk.first
        // it would never get anywhere, so all that's left is one step
        Growing(by:) if by <= 1 -> max_int64 + 1
        Growing(by:) -> level * by
      }
      let #(level, level_start) = case level == max_int64, next > max_int64 {
        True, _ -> #(level, max_int64)
        False, True -> #(max_int64, lowest_like(layout, max_int64))
        False, False -> #(next, lowest_like(layout, next))
      }
      walk_steps(walk, slot, value, seen, 0, level, level_start, found)
    }
    False if slot + 1 >= layout.slots -> list.reverse([#(value, added), ..found])
    False -> {
      let slot = slot + 1
      let times = dict.get(counts, slot) |> result.unwrap(0)
      let value = value_at(layout, slot)
      let seen = seen + times
      walk_steps(
        walk,
        slot,
        value,
        seen,
        added + times,
        level,
        level_start,
        found,
      )
    }
  }
}
