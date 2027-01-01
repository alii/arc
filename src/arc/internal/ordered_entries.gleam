// §24.1.5 keeps insertion order with seqs; next_seq never resets

import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option}
import gleam/result

pub opaque type OrderedEntries(k, v) {
  AppendedEntries(
    entries: Dict(k, v),
    order: Dict(Int, k),
    next_seq: Int,
    first_seq: Int,
    base: Int,
  )
  OrderedEntries(
    entries: Dict(k, #(Int, v)),
    // or a TreeArray(k), which has less to it but keeps room for the deleted
    order: Dict(Int, k),
    next_seq: Int,
    first_seq: Int,
    base: Int,
  )
}

pub fn new() -> OrderedEntries(k, v) {
  AppendedEntries(
    entries: dict.new(),
    order: dict.new(),
    next_seq: 0,
    first_seq: 0,
    base: 0,
  )
}

@external(erlang, "arc_ordered_entries_ffi", "insert")
pub fn insert(
  table: OrderedEntries(k, v),
  key: k,
  val: v,
) -> OrderedEntries(k, v)

@external(erlang, "arc_ordered_entries_ffi", "from_list")
pub fn from_list(entries: List(#(k, v))) -> OrderedEntries(k, v)

@external(erlang, "arc_ordered_entries_ffi", "delete")
pub fn delete(
  table: OrderedEntries(k, v),
  key: k,
) -> #(Bool, OrderedEntries(k, v))

@external(erlang, "arc_ordered_entries_ffi", "clear")
pub fn clear(table: OrderedEntries(k, v)) -> OrderedEntries(k, v)

pub fn get(table: OrderedEntries(k, v), key: k) -> Option(v) {
  case table {
    AppendedEntries(entries:, ..) -> dict.get(entries, key)
    OrderedEntries(entries:, ..) ->
      dict.get(entries, key) |> result.map(fn(e) { e.1 })
  }
  |> option.from_result
}

pub fn has(table: OrderedEntries(k, v), key: k) -> Bool {
  case table {
    AppendedEntries(entries:, ..) -> dict.has_key(entries, key)
    OrderedEntries(entries:, ..) -> dict.has_key(entries, key)
  }
}

pub fn size(table: OrderedEntries(k, v)) -> Int {
  case table {
    AppendedEntries(entries:, ..) -> dict.size(entries)
    OrderedEntries(entries:, ..) -> dict.size(entries)
  }
}

pub fn fold(table: OrderedEntries(k, v), acc: a, f: fn(a, k, v) -> a) -> a {
  case table {
    AppendedEntries(entries:, ..) -> dict.fold(entries, acc, f)
    OrderedEntries(entries:, ..) -> {
      use acc, k, entry <- dict.fold(entries, acc)
      f(acc, k, entry.1)
    }
  }
}

pub fn live_values(table: OrderedEntries(k, v)) -> List(v) {
  to_list(table, 0) |> list.map(fn(entry) { entry.1 })
}

/// the live entries from a cursor on, in order
@external(erlang, "arc_ordered_entries_ffi", "to_list")
pub fn to_list(table: OrderedEntries(k, v), cursor: Int) -> List(#(k, v))

@external(erlang, "arc_ordered_entries_ffi", "next_from")
pub fn next_from(
  table: OrderedEntries(k, v),
  cursor: Int,
) -> Option(#(Int, k, v))
