//// histograms for js, each a value that never changes: what changes one gives
//// another in its place

import arc/host.{type Context, type HostMethod, HostMethod}
import arc/rt/types.{
  type JsVal, JFloat, JInt, JNan, KBig, KNum, classify, mk_bigint, mk_number,
  mk_string, mk_undefined,
}
import gleam/float
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import spark/histogram.{type Histogram, Averages, Smoothing, Unsmoothed}
import spark/histogram/density.{type Recorded}
import spark/histogram/portable
import spark/histogram/statistics
import spark/histogram/window.{type Window}
import spark/io.{type Io}
import spark/natives

type Held {
  Values(Histogram)
  Sliding(Window)
  /// a histogram that's ready for quantiles
  Prepared(Recorded)
}

type Call(host) {
  Call(
    ctx: Context(host),
    brand: host.Brand(Held),
    args: List(JsVal),
    now: fn() -> Int,
  )
}

type Answer(host) =
  #(Result(JsVal, JsVal), Context(host))

/// one native for all of it, as most programs need none: what to do, then what
/// to do it with
pub fn native(io: Io) -> HostMethod(host) {
  let brand = host.new_brand()
  let now = fn() {
    case io.now(io.Clock) {
      Ok(io.Number(now)) -> now
      Ok(_) | Error(io.Failure(_)) -> 0
    }
  }
  HostMethod("histogram", 2, fn(ctx, args, _this) {
    use name, ctx <- natives.text(ctx, args, 0)
    let call = Call(ctx:, brand:, args: list.drop(args, 1), now:)
    case name {
      "new" -> make(call)
      "import" -> {
        use data, ctx <- natives.bytes(ctx, args, 1)
        keep_any(Call(..call, ctx:), portable.import_(data))
      }
      "window" -> make_window(call)
      _ ->
        case held(call, 0) {
          Some(Values(histogram)) -> with_histogram(call, name, histogram)
          Some(Sliding(window)) -> with_window(call, name, window)
          Some(Prepared(recorded)) -> quantiles(call, recorded)
          None -> host.type_error(ctx, "not a histogram")
        }
    }
  })
}

fn held(call: Call(host), at: Int) -> Option(Held) {
  host.from_agent(call.ctx.agent, call.brand)
  |> host.read_host(host.arg_at(call.args, at))
}

fn keep_held(call: Call(host), value: Held) -> #(JsVal, Context(host)) {
  let #(object, kept) =
    host.from_agent(call.ctx.agent, call.brand)
    |> host.alloc_host_object(value, None)
  #(object, host.Context(..call.ctx, agent: kept.agent))
}

fn keep(call: Call(host), value: Held) -> Answer(host) {
  let #(object, ctx) = keep_held(call, value)
  #(Ok(object), ctx)
}

fn keep_any(call: Call(host), histogram: Option(Histogram)) -> Answer(host) {
  case histogram {
    Some(histogram) -> keep(call, Values(histogram))
    None -> #(Ok(mk_undefined()), call.ctx)
  }
}

// every whole number that js has, as a number or a bigint
fn whole(call: Call(host), at: Int) -> Int {
  case classify(host.arg_at(call.args, at)) {
    KBig(n) | KNum(JInt(n)) -> n
    KNum(JFloat(n)) -> float.truncate(n)
    _ -> 0
  }
}

fn fraction(call: Call(host), at: Int) -> Float {
  case classify(host.arg_at(call.args, at)) {
    KNum(JInt(n)) -> int.to_float(n)
    KNum(JFloat(n)) -> n
    _ -> 0.0
  }
}

fn number(x: Float) -> JsVal {
  mk_number(JFloat(x))
}

fn number_or_nan(x: Option(Float)) -> JsVal {
  option.map(x, number) |> option.unwrap(mk_number(JNan))
}

fn numbers(call: Call(host), values: List(JsVal)) -> Answer(host) {
  let #(array, ctx) = host.array(call.ctx, values)
  #(Ok(array), ctx)
}

fn make(call: Call(host)) -> Answer(host) {
  histogram.new(
    whole(call, 0),
    whole(call, 1),
    whole(call, 2),
    fraction(call, 3),
    whole(call, 4),
  )
  |> keep_any(call, _)
}

fn with_histogram(
  call: Call(host),
  name: String,
  histogram: Histogram,
) -> Answer(host) {
  let become = fn(histogram) { keep(call, Values(histogram)) }
  let answer = fn(value) { #(Ok(value), call.ctx) }
  case name {
    "record" -> become(histogram.record(histogram, whole(call, 1)))
    "recordDelta" -> become(histogram.record_delta(histogram, call.now()))
    "recordCorrected" ->
      histogram
      |> histogram.record_corrected(whole(call, 1), whole(call, 2))
      |> become
    "reset" -> become(histogram.reset(histogram))
    "count" -> answer(mk_bigint(histogram.total))
    "exceeds" -> answer(mk_bigint(histogram.exceeds))
    "resets" -> answer(mk_bigint(histogram.resets))
    "min" -> answer(mk_bigint(histogram.smallest(histogram)))
    "max" -> answer(mk_bigint(histogram.largest(histogram)))
    "mean" -> answer(number_or_nan(statistics.mean(histogram)))
    "stddev" -> answer(number_or_nan(statistics.deviation(histogram)))
    "skewness" -> answer(number(statistics.skewness(histogram)))
    "kurtosis" -> answer(number(statistics.kurtosis(histogram)))
    "averages" -> numbers(call, list.map(averages(histogram), number))
    "countAt" ->
      answer(mk_bigint(histogram.count_at(histogram, whole(call, 1))))
    "cdf" -> answer(number(histogram.share_up_to(histogram, whole(call, 1))))
    "percentile" ->
      answer(mk_bigint(histogram.percentile(histogram, fraction(call, 1))))
    "percentiles" ->
      histogram.percentiles(histogram)
      |> list.flat_map(fn(step) { [number(step.0), mk_bigint(step.1)] })
      |> numbers(call, _)
    "percentilesAt" ->
      histogram.percentiles_at(histogram, floats(call, 1))
      |> list.map(mk_bigint)
      |> numbers(call, _)
    "linearBuckets" ->
      histogram.steps(histogram, whole(call, 1), histogram.Linear)
      |> in_steps(call, _)
    "logBuckets" ->
      histogram.steps(
        histogram,
        whole(call, 1),
        histogram.Growing(by: whole(call, 2)),
      )
      |> in_steps(call, _)
    "meanCI" ->
      case statistics.mean_interval(histogram, fraction(call, 1)) {
        Some(statistics.Interval(value:, ends: Some(#(lower, upper)))) ->
          numbers(call, [number(value), number(lower), number(upper)])
        Some(statistics.Interval(value:, ends: None)) ->
          numbers(call, [number(value), mk_number(JNan), mk_number(JNan)])
        None -> numbers(call, list.repeat(mk_number(JNan), 3))
      }
    "percentileCI" -> {
      let #(value, lower, upper) =
        statistics.percentile_interval(
          histogram,
          fraction(call, 1),
          fraction(call, 2),
        )
      numbers(call, [mk_bigint(value), mk_bigint(lower), mk_bigint(upper)])
    }
    "export" -> {
      let #(buffer, ctx) =
        host.array_buffer(call.ctx, portable.export(histogram))
      #(Ok(buffer), ctx)
    }
    "prepare" -> {
      let recorded = density.recorded(histogram)
      let #(object, ctx) = keep_held(call, Prepared(recorded))
      numbers(Call(..call, ctx:), [
        object,
        mk_bigint(recorded.total),
        mk_bigint(recorded.size),
      ])
    }
    _ ->
      case held(call, 1) {
        Some(Values(other)) -> with_both(call, name, histogram, other)
        Some(_) | None -> host.type_error(call.ctx, "not a histogram")
      }
  }
}

fn averages(histogram: Histogram) -> List(Float) {
  case histogram.smoothing {
    Smoothing(averages: Some(Averages(mean:, variance:, error_rate:)), ..) -> [
      mean,
      histogram.sqrt(variance),
      error_rate,
    ]
    Smoothing(averages: None, ..) | Unsmoothed -> [0.0, 0.0, 0.0]
  }
}

fn in_steps(call: Call(host), steps: List(#(Int, Int))) -> Answer(host) {
  list.flat_map(steps, fn(step) { [mk_bigint(step.0), mk_bigint(step.1)] })
  |> numbers(call, _)
}

fn with_both(
  call: Call(host),
  name: String,
  one: Histogram,
  other: Histogram,
) -> Answer(host) {
  let answer = fn(value) { #(Ok(number(value)), call.ctx) }
  case name {
    "add" -> keep(call, Values(histogram.add(one, other)))
    "subtract" -> keep(call, Values(histogram.subtract(one, other)))
    "diff" ->
      case histogram.diff(one, other) {
        Ok(histogram) -> keep(call, Values(histogram))
        Error(histogram.Incompatible) -> failed(call, "incompatible")
        Error(histogram.WasReset) -> failed(call, "reset")
        Error(histogram.NotEarlier) -> failed(call, "not earlier")
      }
    "ksTest" -> answer(statistics.kolmogorov_smirnov(one, other))
    "cohensD" -> answer(statistics.cohens_d(one, other))
    "cliffsD" -> answer(statistics.cliffs_delta(one, other))
    "mannWhitneyTest" -> {
      let statistics.MannWhitney(u:, z:, p:) =
        statistics.mann_whitney(one, other)
      numbers(call, [number(u), number(z), number(p)])
    }
    _ -> {
      let statistics.Welch(t:, freedom:, p:, lower:, upper:) =
        statistics.welch(one, other, fraction(call, 2))
      [t, freedom, p, lower, upper] |> list.map(number) |> numbers(call, _)
    }
  }
}

fn failed(call: Call(host), why: String) -> Answer(host) {
  #(Ok(mk_string(why)), call.ctx)
}

fn make_window(call: Call(host)) -> Answer(host) {
  let now = case classify(host.arg_at(call.args, 4)) {
    types.KBool(True) -> Some(call.now())
    _ -> None
  }
  let window =
    window.new(
      whole(call, 0),
      whole(call, 1),
      whole(call, 2),
      whole(call, 3),
      whole(call, 5),
      now,
    )
  case window {
    Some(window) -> keep(call, Sliding(window))
    None -> #(Ok(mk_undefined()), call.ctx)
  }
}

fn with_window(call: Call(host), name: String, window: Window) -> Answer(host) {
  case name {
    "record" ->
      window.record(window, whole(call, 1), call.now())
      |> Sliding
      |> keep(call, _)
    "reset" -> keep(call, Sliding(window.reset(window, call.now())))
    _ -> keep(call, Values(window.snapshot(window, call.now())))
  }
}

// the quantiles for these shares, where the first and the last one are 0 and 1
// if they're asked for at all
fn quantiles(call: Call(host), recorded: Recorded) -> Answer(host) {
  let spread = case whole(call, 2) {
    0 -> density.Nowhere
    1 -> density.WideBuckets
    _ -> density.Everywhere
  }
  let #(lowest, highest) = density.ends(recorded, spread)
  list.map(floats(call, 1), fn(share) {
    case share {
      0.0 -> lowest
      1.0 -> highest
      _ -> density.quantile(recorded, share, spread)
    }
    |> float.clamp(lowest, highest)
    |> number
  })
  |> numbers(call, _)
}

// what a Float64Array holds
fn floats(call: Call(host), at: Int) -> List(Float) {
  case host.bytes(call.ctx, host.arg_at(call.args, at)) {
    Some(bytes) -> read_floats(bytes, [])
    None -> []
  }
}

fn read_floats(bytes: BitArray, floats: List(Float)) -> List(Float) {
  case bytes {
    <<x:float-little-64, rest:bytes>> -> read_floats(rest, [x, ..floats])
    _ -> list.reverse(floats)
  }
}
