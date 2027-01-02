//// the bytes that node's histograms are exported to: a CBOR map whose keys are
//// numbers

import gleam/bit_array
import gleam/bool
import gleam/dict
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import spark/histogram.{
  type Averages, type Histogram, type Smoothing, Averages, Histogram, Layout,
  Smoothing, Unsmoothed, max_int64,
}

// cbor's types
const whole = 0

const array = 4

const map = 5

const tag = 6

const simple = 7

fn head(major: Int, n: Int) -> BitArray {
  case n {
    _ if n <= 23 -> <<major:3, n:5>>
    _ if n <= 0xff -> <<major:3, 24:5, n:8>>
    _ if n <= 0xffff -> <<major:3, 25:5, n:16>>
    _ if n <= 0xffffffff -> <<major:3, 26:5, n:32>>
    _ -> <<major:3, 27:5, n:64>>
  }
}

fn number(n: Int) -> BitArray {
  head(whole, n)
}

fn fraction(x: Float) -> BitArray {
  <<simple:3, 27:5, x:float-64>>
}

pub fn export(histogram: Histogram) -> BitArray {
  let Histogram(layout:, offset:, smoothing:, ..) = histogram
  let Layout(slots:, ..) = layout
  let counts =
    dict.to_list(histogram.counts)
    |> list.map(fn(entry) { #({ entry.0 - offset + slots } % slots, entry.1) })
    |> list.sort(fn(a, b) { int.compare(a.0, b.0) })
  let #(_, pairs) = {
    use before, #(slot, count) <- list.map_fold(counts, 0)
    #(slot, [number(slot - before), number(count)])
  }
  let fields = [
    number(2),
    number(layout.lowest),
    number(layout.highest),
    number(layout.figures),
    number(histogram.total),
    number(histogram.min),
    number(histogram.max),
    number(offset),
    fraction(histogram.ratio),
    number(slots),
    bit_array.concat([
      head(array, 2 * list.length(pairs)),
      ..list.flatten(pairs)
    ]),
  ]
  case smoothing {
    Unsmoothed -> fields
    Smoothing(alpha:, threshold:, averages:) -> {
      let averages =
        option.unwrap(
          averages,
          Averages(mean: 0.0, variance: 0.0, error_rate: 0.0),
        )
      list.append(fields, [
        keyed([
          fraction(alpha),
          fraction(averages.mean),
          fraction(averages.variance),
          fraction(averages.error_rate),
          number(threshold),
        ]),
      ])
    }
  }
  |> keyed
}

fn keyed(values: List(BitArray)) -> BitArray {
  let pairs =
    list.index_map(values, fn(value, key) { [number(key), value] })
    |> list.flatten
  bit_array.concat([head(map, list.length(values)), ..pairs])
}

// ---- and back ----

type Fields {
  Fields(
    version: Int,
    lowest: Int,
    highest: Int,
    figures: Int,
    total: Option(Int),
    min: Option(Int),
    max: Option(Int),
    offset: Int,
    ratio: Float,
    slots: Int,
    counts: List(#(Int, Int)),
    alpha: Float,
    averages: Averages,
    threshold: Int,
    has_unknown: Bool,
  )
}

const max_int32 = 2_147_483_647

// how deep what's skipped may go
const max_depth = 16

/// None for anything that `export`, or node's, can't have made
pub fn import_(data: BitArray) -> Option(Histogram) {
  let fields =
    Fields(
      version: 1,
      lowest: 1,
      highest: max_int64,
      figures: 3,
      total: None,
      min: None,
      max: None,
      offset: 0,
      ratio: 1.0,
      slots: 0,
      counts: [],
      alpha: 0.0,
      averages: Averages(mean: 0.0, variance: 0.0, error_rate: 0.0),
      threshold: 0,
      has_unknown: False,
    )
  {
    use #(size, data) <- result.try(read_head(data, map))
    use #(fields, _rest) <- result.try(read_fields(
      data,
      size,
      11,
      [],
      fields,
      read_field,
    ))
    // the first version has nothing else in it
    use <- bool.guard(fields.version == 1 && fields.has_unknown, Error(Nil))
    build(fields)
  }
  |> option.from_result
}

fn build(fields: Fields) -> Result(Histogram, Nil) {
  let Fields(alpha:, offset:, slots:, counts:, ratio:, ..) = fields
  use empty <- result.try(
    histogram.new(fields.lowest, fields.highest, fields.figures, 0.0, 0)
    |> option.to_result(Nil),
  )
  use <- bool.guard(empty.layout.slots != slots || offset >= slots, Error(Nil))
  use #(counts, total) <- result.try({
    use #(counts, total), #(slot, count) <- list.try_fold(counts, #([], 0))
    let total = total + count
    case slot < slots && total <= max_int64 {
      True if count == 0 -> Ok(#(counts, total))
      True -> Ok(#([#({ slot + offset } % slots, count), ..counts], total))
      False -> Error(Nil)
    }
  })
  use <- bool.guard(option.unwrap(fields.total, total) != total, Error(Nil))
  let histogram =
    Histogram(..empty, counts: dict.from_list(counts), offset:, ratio:)
    |> histogram.recounted
  Ok(
    Histogram(
      ..histogram,
      min: option.unwrap(fields.min, histogram.min),
      max: option.unwrap(fields.max, histogram.max),
      smoothing: smoothing(alpha, fields),
    ),
  )
}

fn smoothing(alpha: Float, fields: Fields) -> Smoothing {
  case alpha >. 0.0 && alpha <. 1.0 {
    True -> {
      let Fields(threshold:, averages:, ..) = fields
      Smoothing(alpha:, threshold:, averages: Some(averages))
    }
    False -> Unsmoothed
  }
}

// a map's keys may come in any order, but each only once if it's one that we
// know
fn read_fields(
  data: BitArray,
  left: Int,
  last_known: Int,
  seen: List(Int),
  fields: Fields,
  read: fn(Int, Fields, BitArray) -> Result(#(Fields, BitArray), Nil),
) -> Result(#(Fields, BitArray), Nil) {
  use <- bool.guard(left == 0, Ok(#(fields, data)))
  use #(key, data) <- result.try(read_head(data, whole))
  use <- bool.guard(list.contains(seen, key), Error(Nil))
  use #(fields, data) <- result.try(read(key, fields, data))
  let seen = case key > last_known {
    True -> seen
    False -> [key, ..seen]
  }
  read_fields(data, left - 1, last_known, seen, fields, read)
}

fn read_field(
  key: Int,
  fields: Fields,
  data: BitArray,
) -> Result(#(Fields, BitArray), Nil) {
  let number = fn(most, next) {
    use #(n, data) <- result.try(read_number(data, most))
    Ok(#(next(n), data))
  }
  case key {
    0 -> {
      use #(version, data) <- result.try(read_number(data, 2))
      use <- bool.guard(version == 0, Error(Nil))
      Ok(#(Fields(..fields, version:), data))
    }
    1 -> number(max_int64, fn(lowest) { Fields(..fields, lowest:) })
    2 -> number(max_int64, fn(highest) { Fields(..fields, highest:) })
    3 -> number(max_int32, fn(figures) { Fields(..fields, figures:) })
    4 -> number(max_int64, fn(total) { Fields(..fields, total: Some(total)) })
    5 -> number(max_int64, fn(min) { Fields(..fields, min: Some(min)) })
    6 -> number(max_int64, fn(max) { Fields(..fields, max: Some(max)) })
    7 -> number(max_int32, fn(offset) { Fields(..fields, offset:) })
    8 -> {
      use #(ratio, data) <- result.try(read_float(data))
      Ok(#(Fields(..fields, ratio:), data))
    }
    9 -> number(max_int32, fn(slots) { Fields(..fields, slots:) })
    10 -> {
      use #(size, data) <- result.try(read_head(data, array))
      use <- bool.guard(
        int.is_odd(size) || size > bit_array.byte_size(data),
        Error(Nil),
      )
      use #(counts, data) <- result.try(read_counts(data, size / 2, 0, []))
      Ok(#(Fields(..fields, counts:), data))
    }
    11 -> {
      use #(size, data) <- result.try(read_head(data, map))
      read_fields(data, size, 4, [], fields, read_average)
    }
    _ -> {
      use data <- result.try(skip(data, 0))
      Ok(#(Fields(..fields, has_unknown: True), data))
    }
  }
}

fn read_average(
  key: Int,
  fields: Fields,
  data: BitArray,
) -> Result(#(Fields, BitArray), Nil) {
  let averages = fields.averages
  let number = fn(next) {
    use #(x, data) <- result.try(read_float(data))
    Ok(#(next(x), data))
  }
  let average = fn(next) {
    use x <- number
    Fields(..fields, averages: next(x))
  }
  case key {
    0 -> number(fn(alpha) { Fields(..fields, alpha:) })
    1 -> average(fn(mean) { Averages(..averages, mean:) })
    2 -> average(fn(variance) { Averages(..averages, variance:) })
    3 -> average(fn(error_rate) { Averages(..averages, error_rate:) })
    4 -> {
      use #(threshold, data) <- result.try(read_number(data, max_int64))
      Ok(#(Fields(..fields, threshold:), data))
    }
    _ -> {
      use data <- result.try(skip(data, 0))
      Ok(#(Fields(..fields, has_unknown: True), data))
    }
  }
}

// each slot is given by how far it's from the one before
fn read_counts(
  data: BitArray,
  left: Int,
  before: Int,
  counts: List(#(Int, Int)),
) -> Result(#(List(#(Int, Int)), BitArray), Nil) {
  use <- bool.guard(left == 0, Ok(#(list.reverse(counts), data)))
  use #(distance, data) <- result.try(read_number(data, max_int32))
  use #(count, data) <- result.try(read_number(data, max_int64))
  use <- bool.guard(distance == 0 && counts != [], Error(Nil))
  let slot = before + distance
  use <- bool.guard(slot > max_int32, Error(Nil))
  read_counts(data, left - 1, slot, [#(slot, count), ..counts])
}

// the number that an item of this type begins with
fn read_head(data: BitArray, wanted: Int) -> Result(#(Int, BitArray), Nil) {
  case data {
    <<major:3, size:5, rest:bytes>> if major == wanted ->
      read_argument(size, rest)
    _ -> Error(Nil)
  }
}

fn read_argument(size: Int, data: BitArray) -> Result(#(Int, BitArray), Nil) {
  case size, data {
    24, <<n:8, rest:bytes>> -> Ok(#(n, rest))
    25, <<n:16, rest:bytes>> -> Ok(#(n, rest))
    26, <<n:32, rest:bytes>> -> Ok(#(n, rest))
    27, <<n:64, rest:bytes>> -> Ok(#(n, rest))
    n, _ if n <= 23 -> Ok(#(n, data))
    _, _ -> Error(Nil)
  }
}

fn read_number(data: BitArray, most: Int) -> Result(#(Int, BitArray), Nil) {
  use #(n, data) <- result.try(read_head(data, whole))
  case n <= most {
    True -> Ok(#(n, data))
    False -> Error(Nil)
  }
}

// a whole number will do too. Erlang's floats are all finite
fn read_float(data: BitArray) -> Result(#(Float, BitArray), Nil) {
  case data {
    <<0xfb, x:float-64, rest:bytes>> -> Ok(#(x, rest))
    _ -> {
      use #(n, data) <- result.map(read_head(data, whole))
      #(int.to_float(n), data)
    }
  }
}

fn skip(data: BitArray, depth: Int) -> Result(BitArray, Nil) {
  case data {
    _ if depth > max_depth -> Error(Nil)
    <<major:3, size:5, rest:bytes>> if major == simple ->
      case size {
        _ if size <= 23 -> Ok(rest)
        _ if size <= 27 -> drop(rest, int.bitwise_shift_left(1, size - 24))
        _ -> Error(Nil)
      }
    <<major:3, size:5, rest:bytes>> -> {
      use #(n, rest) <- result.try(read_argument(size, rest))
      let fits = n <= bit_array.byte_size(rest)
      case major {
        // bytes and text
        2 | 3 -> drop(rest, n)
        _ if major == array && fits -> skip_all(rest, n, depth + 1)
        _ if major == map && fits -> skip_all(rest, 2 * n, depth + 1)
        _ if major == array || major == map -> Error(Nil)
        _ if major == tag -> skip(rest, depth + 1)
        _ -> Ok(rest)
      }
    }
    _ -> Error(Nil)
  }
}

fn skip_all(data: BitArray, left: Int, depth: Int) -> Result(BitArray, Nil) {
  use <- bool.guard(left == 0, Ok(data))
  use data <- result.try(skip(data, depth))
  skip_all(data, left - 1, depth)
}

fn drop(data: BitArray, size: Int) -> Result(BitArray, Nil) {
  let all = bit_array.byte_size(data)
  bit_array.slice(data, size, all - size)
}
