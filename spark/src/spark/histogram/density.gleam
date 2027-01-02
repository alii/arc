//// node's quantile-respectful density estimate: quantiles as Harrell and Davis
//// work them out, each from all the values near it

import gleam/bool
import gleam/dict.{type Dict}
import gleam/float
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import spark/histogram.{type Histogram}
import spark/histogram/distributions.{type Beta}

/// what a histogram has recorded, in a form that's quick to look through
pub type Recorded {
  Recorded(total: Int, size: Int, buckets: Dict(Int, Bucket))
}

pub type Bucket {
  Bucket(
    value: Float,
    width: Float,
    count: Int,
    /// with those of the smaller values
    up_to: Int,
  )
}

/// which buckets have their values spread over all that they could be
pub type Spread {
  Nowhere
  /// the ones that stand for more than one whole number
  WideBuckets
  Everywhere
}

pub fn recorded(histogram: Histogram) -> Recorded {
  let layout = histogram.layout
  let #(size, _, buckets) = {
    use #(at, before, buckets), #(slot, count) <- list.fold(
      histogram.recorded(histogram),
      #(0, 0, []),
    )
    let width = histogram.width_at(layout, histogram.value_at(layout, slot))
    let up_to = before + count
    let bucket =
      Bucket(
        value: int.to_float(histogram.middle_of(layout, slot)),
        width: int.to_float(width),
        count:,
        up_to:,
      )
    #(at + 1, up_to, [#(at, bucket), ..buckets])
  }
  Recorded(total: histogram.total, size:, buckets: dict.from_list(buckets))
}

fn bucket(recorded: Recorded, at: Int) -> Bucket {
  dict.get(recorded.buckets, at)
  |> result.unwrap(Bucket(value: 0.0, width: 1.0, count: 0, up_to: 0))
}

fn is_spread(bucket: Bucket, spread: Spread) -> Bool {
  case spread {
    Nowhere -> False
    WideBuckets -> bucket.count > 1 && bucket.width >. 1.0
    Everywhere -> bucket.count > 1
  }
}

// the smallest and the largest value that a bucket stands for. Nothing is known
// to lie outside of the first and the last one's
fn range(recorded: Recorded, at: Int, spread: Spread) -> #(Float, Float) {
  let bucket = bucket(recorded, at)
  let Bucket(value:, width:, ..) = bucket
  use <- bool.guard(!is_spread(bucket, spread), #(value, value))
  let half = width /. 2.0
  case at == 0, at + 1 == recorded.size {
    True, False -> #(value, value +. half)
    False, True -> #(value -. half, value)
    _, _ -> #(value -. half, value +. half)
  }
}

/// the smallest and the largest quantile there can be
pub fn ends(recorded: Recorded, spread: Spread) -> #(Float, Float) {
  #(range(recorded, 0, spread).0, range(recorded, recorded.size - 1, spread).1)
}

pub fn quantile(recorded: Recorded, share: Float, spread: Spread) -> Float {
  let total = int.to_float(recorded.total)
  let beta =
    distributions.beta(
      { total +. 1.0 } *. share,
      { total +. 1.0 } *. { 1.0 -. share },
      True,
    )
  let reflected = distributions.reflect(beta)
  let all = #(0, recorded.size)
  let #(first, end) = case beta.has_rough_share, recorded.size >= 512 {
    True, _ -> {
      // less than 2e-33 lies further out than this
      let reach = 12.0 *. beta.deviation
      let lower = float.max(0.0, beta.mean -. reach) *. total
      let upper = float.min(1.0, beta.mean +. reach) *. total
      let reaches = fn(count) {
        fn(at) { int.to_float(bucket(recorded, at).up_to) >=. count }
      }
      let first = search(0, recorded.size, reaches(lower))
      let last = search(first, recorded.size, reaches(upper))
      #(first, int.min(last + 1, recorded.size))
    }
    False, True -> support(recorded, beta, reflected) |> option.unwrap(all)
    False, False -> all
  }
  let before = case first {
    0 -> 0
    _ -> bucket(recorded, first - 1).up_to
  }
  let #(share_before, front) =
    distributions.beta_share(beta, int.to_float(before) /. total)
  let #(lowest, highest) = ends(recorded, spread)
  Sum(
    quantile: lowest *. share_before,
    before:,
    front:,
    below: share_before,
    above: None,
  )
  |> add_buckets(recorded, beta, reflected, spread, first, end, _)
  |> fn(sum) {
    let left = option.unwrap(sum.above, 1.0 -. sum.below)
    sum.quantile +. highest *. float.clamp(left, 0.0, 1.0)
  }
}

// the first one from `low` up that this is so for, when it's so for all after
// that
fn search(low: Int, high: Int, is_so: fn(Int) -> Bool) -> Int {
  use <- bool.guard(low >= high, low)
  let middle = low + { high - low } / 2
  case is_so(middle) {
    True -> search(low, middle, is_so)
    False -> search(middle + 1, high, is_so)
  }
}

// 2 to the power of -80: what lies further out than this can't change a
// quantile of 64 bit numbers
const tail = 8.271806125530277e-25

// the buckets that count, as the first one and the one after the last
fn support(
  recorded: Recorded,
  beta: Beta,
  reflected: Beta,
) -> Option(#(Int, Int)) {
  let total = int.to_float(recorded.total)
  let first =
    search(0, recorded.size, fn(at) {
      let rank = int.to_float(bucket(recorded, at).up_to) /. total
      distributions.beta_share(beta, rank).0 >=. tail
    })
  let last =
    search(first, recorded.size, fn(at) {
      let left = int.to_float(recorded.total - bucket(recorded, at).up_to)
      distributions.beta_share(reflected, left /. total).0 <=. tail
    })
  case last < recorded.size {
    True -> Some(#(first, last + 1))
    False -> None
  }
}

type Sum {
  Sum(
    quantile: Float,
    /// how many values there were so far, and the density after them
    before: Int,
    front: Float,
    /// the share of the distribution so far, and from its middle on the share
    /// that's left, so that small ones at the end stay exact
    below: Float,
    above: Option(Float),
  )
}

fn add_buckets(
  recorded: Recorded,
  beta: Beta,
  reflected: Beta,
  spread: Spread,
  at: Int,
  end: Int,
  sum: Sum,
) -> Sum {
  use <- bool.guard(at >= end, sum)
  let total = int.to_float(recorded.total)
  let bucket = bucket(recorded, at)
  let up_to = int.to_float(bucket.up_to) /. total
  let #(mass, front, below, above) = case up_to <=. beta.symmetry_point {
    True -> {
      let #(share, front) = distributions.beta_share(beta, up_to)
      let below = float.clamp(share, sum.below, 1.0)
      #(below -. sum.below, front, below, sum.above)
    }
    False -> {
      let left = int.to_float(recorded.total - bucket.up_to) /. total
      let #(share, front) = distributions.beta_share(reflected, left)
      let most = option.unwrap(sum.above, 1.0 -. sum.below)
      let above = float.clamp(share, 0.0, most)
      #(most -. above, front, sum.below, Some(above))
    }
  }
  let more = case is_spread(bucket, spread) {
    False -> bucket.value *. mass
    True -> {
      let both = beta.a +. beta.b
      let width = int.to_float(bucket.count) /. total
      let from = int.to_float(sum.before) /. total
      let moment =
        { beta.a /. both -. from } *. mass -. { front -. sum.front } /. both
      let moment = float.clamp(moment, 0.0, width *. mass)
      let #(lower, upper) = range(recorded, at, spread)
      lower *. mass +. { upper -. lower } *. moment /. width
    }
  }
  Sum(
    quantile: sum.quantile +. more,
    before: bucket.up_to,
    front:,
    below:,
    above:,
  )
  |> add_buckets(recorded, beta, reflected, spread, at + 1, end, _)
}
