//// What a Map or a Set holds, with the order in which the entries came. See
//// arc_ordered_entries_ffi for what it is made of

import gleam/list
import gleam/option.{type Option}

pub type OrderedEntries(k, v)

@external(erlang, "arc_ordered_entries_ffi", "new")
pub fn new() -> OrderedEntries(k, v)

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

@external(erlang, "arc_ordered_entries_ffi", "get")
pub fn get(table: OrderedEntries(k, v), key: k) -> Option(v)

pub fn has(table: OrderedEntries(k, v), key: k) -> Bool {
  has_key(key, table)
}

@external(erlang, "arc_ordered_entries_ffi", "has")
fn has_key(key: k, table: OrderedEntries(k, v)) -> Bool

@external(erlang, "arc_ordered_entries_ffi", "size")
pub fn size(table: OrderedEntries(k, v)) -> Int

/// in no order
@external(erlang, "arc_ordered_entries_ffi", "fold")
pub fn fold(table: OrderedEntries(k, v), acc: a, f: fn(a, k, v) -> a) -> a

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
