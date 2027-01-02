//// what node's histograms can say about their values, as src/histogram.cc
//// works it out

import gleam/bool
import gleam/dict
import gleam/float
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import spark/histogram.{type Histogram, Histogram, sqrt}
import spark/histogram/distributions

/// None for no values
pub fn mean(histogram: Histogram) -> Option(Float) {
  use <- bool.guard(histogram.total == 0, None)
  let total = {
    use total, #(slot, times) <- list.fold(histogram.recorded(histogram), 0.0)
    total +. int.to_float(times) *. middle(histogram, slot)
  }
  Some(total /. int.to_float(histogram.total))
}

fn middle(histogram: Histogram, slot: Int) -> Float {
  int.to_float(histogram.middle_of(histogram.layout, slot))
}

pub fn deviation(histogram: Histogram) -> Option(Float) {
  use mean <- option.map(mean(histogram))
  sqrt(variance(histogram, mean))
}

fn variance(histogram: Histogram, mean: Float) -> Float {
  let squares = {
    use total, #(slot, times) <- list.fold(histogram.recorded(histogram), 0.0)
    let distance = middle(histogram, slot) -. mean
    total +. distance *. distance *. int.to_float(times)
  }
  squares /. int.to_float(histogram.total)
}

pub fn skewness(histogram: Histogram) -> Float {
  use variance, cubes <- shape(histogram, 3, fn(distance, squared) {
    squared *. distance
  })
  cubes /. { variance *. sqrt(variance) }
}

pub fn kurtosis(histogram: Histogram) -> Float {
  use variance, fourths <- shape(histogram, 4, fn(_distance, squared) {
    squared *. squared
  })
  fourths /. { variance *. variance } -. 3.0
}

// 0 for too few values, and for ones that are all the same
fn shape(
  histogram: Histogram,
  at_least: Int,
  power: fn(Float, Float) -> Float,
  next: fn(Float, Float) -> Float,
) -> Float {
  let Histogram(total:, ..) = histogram
  case mean(histogram) {
    Some(mean) if total >= at_least -> {
      let #(squares, powers) = {
        use #(squares, powers), #(slot, times) <- list.fold(
          histogram.recorded(histogram),
          #(0.0, 0.0),
        )
        let times = int.to_float(times)
        let distance = middle(histogram, slot) -. mean
        let squared = distance *. distance
        #(
          squares +. times *. squared,
          powers +. times *. power(distance, squared),
        )
      }
      let total = int.to_float(total)
      case squares /. total {
        0.0 -> 0.0
        variance -> next(variance, powers /. total)
      }
    }
    Some(_) | None -> 0.0
  }
}

/// a number, and the ends of the range that it's likely in
pub type Interval {
  Interval(value: Float, ends: Option(#(Float, Float)))
}

/// None for no values, and no ends for a single one
pub fn mean_interval(
  histogram: Histogram,
  confidence: Float,
) -> Option(Interval) {
  use mean <- option.map(mean(histogram))
  let count = int.to_float(histogram.total)
  use <- bool.guard(histogram.total < 2, Interval(mean, None))
  let deviation = sqrt(variance(histogram, mean))
  use <- bool.guard(deviation == 0.0, Interval(mean, Some(#(mean, mean))))
  let variance = deviation *. deviation *. count /. { count -. 1.0 }
  let margin =
    distributions.student_quantile({ 1.0 -. confidence } /. 2.0, count -. 1.0)
    *. sqrt(variance /. count)
  Interval(mean, Some(#(mean -. margin, mean +. margin)))
}

// a histogram's mean, its variance as a sample of something larger, and its
// count
fn sample(histogram: Histogram) -> Option(#(Float, Float, Float)) {
  use mean <- option.then(mean(histogram))
  use <- bool.guard(histogram.total < 2, None)
  let count = int.to_float(histogram.total)
  let deviation = sqrt(variance(histogram, mean))
  Some(#(mean, deviation *. deviation *. count /. { count -. 1.0 }, count))
}

pub type Welch {
  Welch(t: Float, freedom: Float, p: Float, lower: Float, upper: Float)
}

pub fn welch(one: Histogram, other: Histogram, confidence: Float) -> Welch {
  case sample(one), sample(other) {
    Some(#(mean1, variance1, count1)), Some(#(mean2, variance2, count2))
      if variance1 >. 0.0 || variance2 >. 0.0
    -> {
      let error1 = variance1 /. count1
      let error2 = variance2 /. count2
      let error = error1 +. error2
      let difference = mean1 -. mean2
      let t = difference /. sqrt(error)
      let freedom =
        error
        *. error
        /. {
          error1
          *. error1
          /. { count1 -. 1.0 }
          +. error2
          *. error2
          /. { count2 -. 1.0 }
        }
      let below = float.negate(float.absolute_value(t))
      let margin =
        distributions.student_quantile({ 1.0 -. confidence } /. 2.0, freedom)
        *. sqrt(error)
      Welch(
        t:,
        freedom:,
        p: 2.0 *. distributions.student_share(below, freedom),
        lower: difference -. margin,
        upper: difference +. margin,
      )
    }
    _, _ -> Welch(t: 0.0, freedom: 0.0, p: 1.0, lower: 0.0, upper: 0.0)
  }
}

pub fn cohens_d(one: Histogram, other: Histogram) -> Float {
  case sample(one), sample(other) {
    Some(#(mean1, variance1, count1)), Some(#(mean2, variance2, count2)) -> {
      let pooled =
        { { count1 -. 1.0 } *. variance1 +. { count2 -. 1.0 } *. variance2 }
        /. { count1 +. count2 -. 2.0 }
      case sqrt(pooled) {
        0.0 -> 0.0
        pooled -> { mean1 -. mean2 } /. pooled
      }
    }
    _, _ -> 0.0
  }
}

// both counts at every slot that one of them has
fn side_by_side(one: Histogram, other: Histogram) -> List(#(Int, Int)) {
  dict.combine(
    dict.map_values(one.counts, fn(_slot, times) { #(times, 0) }),
    dict.map_values(other.counts, fn(_slot, times) { #(0, times) }),
    fn(a, b) { #(a.0, b.1) },
  )
  |> dict.to_list
  |> list.sort(fn(a, b) { int.compare(a.0, b.0) })
  |> list.map(fn(entry) { entry.1 })
}

/// the largest distance between how much of each is below any one point
pub fn kolmogorov_smirnov(one: Histogram, other: Histogram) -> Float {
  use <- bool.guard(one.total == 0 || other.total == 0, 0.0)
  let #(_, _, largest) = {
    use #(count1, count2, largest), #(times1, times2) <- list.fold(
      side_by_side(one, other),
      #(0, 0, 0.0),
    )
    let count1 = count1 + times1
    let count2 = count2 + times2
    let share1 = int.to_float(count1) /. int.to_float(one.total)
    let share2 = int.to_float(count2) /. int.to_float(other.total)
    let distance = float.absolute_value(share1 -. share2)
    #(count1, count2, float.max(distance, largest))
  }
  largest
}

// how many pairs of a value from each have the larger one from the first, and
// how many are the same
fn pairs(slots: List(#(Int, Int))) -> #(Float, Float) {
  let #(_, larger, tied) = {
    use #(below, larger, tied), #(times1, times2) <- list.fold(slots, #(
      0,
      0.0,
      0.0,
    ))
    let times = int.to_float(times1)
    #(
      below + times2,
      larger +. times *. int.to_float(below),
      tied +. times *. int.to_float(times2),
    )
  }
  #(larger, tied)
}

pub type MannWhitney {
  MannWhitney(u: Float, z: Float, p: Float)
}

pub fn mann_whitney(one: Histogram, other: Histogram) -> MannWhitney {
  use <- bool.guard(
    one.total == 0 || other.total == 0,
    MannWhitney(u: 0.0, z: 0.0, p: 1.0),
  )
  let slots = side_by_side(one, other)
  let #(larger, tied) = pairs(slots)
  let u = larger +. 0.5 *. tied
  let count1 = int.to_float(one.total)
  let count2 = int.to_float(other.total)
  let count = count1 +. count2
  let ties = {
    use ties, #(times1, times2) <- list.fold(slots, 0.0)
    let times = int.to_float(times1 + times2)
    ties +. times *. times *. times -. times
  }
  let variance =
    { count1 *. count2 /. 12.0 }
    *. { count +. 1.0 -. ties /. { count *. { count -. 1.0 } } }
  use <- bool.guard(variance <=. 0.0, MannWhitney(u:, z: 0.0, p: 1.0))
  let z = { u -. count1 *. count2 /. 2.0 } /. sqrt(variance)
  let below = float.negate(float.absolute_value(z))
  MannWhitney(u:, z:, p: 2.0 *. distributions.normal_share(below))
}

pub fn cliffs_delta(one: Histogram, other: Histogram) -> Float {
  use <- bool.guard(one.total == 0 || other.total == 0, 0.0)
  let #(larger, tied) = pairs(side_by_side(one, other))
  let all = int.to_float(one.total) *. int.to_float(other.total)
  let smaller = all -. larger -. tied
  { larger -. smaller } /. all
}

/// a percentile's value, and the ends of the range that it's likely in
pub fn percentile_interval(
  histogram: Histogram,
  percentile: Float,
  confidence: Float,
) -> #(Int, Int, Int) {
  let value = histogram.percentile(histogram, percentile)
  let count = histogram.total
  use <- bool.guard(count < 2, #(value, value, value))
  let outside = { 1.0 -. confidence } /. 2.0
  let share = fn(rank) {
    distributions.binomial_share(rank - 1, count, percentile /. 100.0)
  }
  let lower = last_rank(0, count, fn(rank) { share(rank) <=. outside })
  let upper = first_rank(0, count, fn(rank) { share(rank) >=. 1.0 -. outside })
  let at = fn(rank) {
    histogram.percentile(
      histogram,
      int.to_float(rank) /. int.to_float(count) *. 100.0,
    )
  }
  #(value, at(lower), at(upper))
}

// the last one that this is so for, when it's so for all up to there
fn last_rank(low: Int, high: Int, is_so: fn(Int) -> Bool) -> Int {
  use <- bool.guard(low >= high, low)
  let middle = low + { high - low + 1 } / 2
  case is_so(middle) {
    True -> last_rank(middle, high, is_so)
    False -> last_rank(low, middle - 1, is_so)
  }
}

fn first_rank(low: Int, high: Int, is_so: fn(Int) -> Bool) -> Int {
  use <- bool.guard(low >= high, low)
  let middle = low + { high - low } / 2
  case is_so(middle) {
    True -> first_rank(low, middle, is_so)
    False -> first_rank(middle + 1, high, is_so)
  }
}
