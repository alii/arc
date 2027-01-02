//// What Map and Set do with all that they hold at once, none of which anyone could tell

import arc/internal/ordered_entries.{type OrderedEntries}
import arc/rt/elements
import arc/rt/gc as rt_gc
import arc/rt/types.{type Agent, type Handle, type JsVal, type MapKey}
import gleam/option.{type Option}

pub type Table =
  OrderedEntries(MapKey, JsVal)

/// what a map made from the iterable holds, or None when going through it shows
@external(erlang, "arc_rt_collections_ffi", "of_entries")
pub fn of_entries(st: Agent, iterable: JsVal) -> Option(#(Table, Agent))

/// the same for a set
@external(erlang, "arc_rt_collections_ffi", "of_values")
pub fn of_values(st: Agent, iterable: JsVal) -> Option(#(Table, Agent))

/// what a set holds, or None when asking it for its size, has and keys() shows
@external(erlang, "arc_rt_iteration_ffi", "set_record")
pub fn held_by(st: Agent, set: JsVal) -> Option(#(Table, Agent))

/// forEach of a map or a set
@external(erlang, "arc_rt_collections_ffi", "each")
pub fn each(
  st: Agent,
  target: Handle,
  call: elements.Callback,
  this: JsVal,
  watch: rt_gc.Watch,
) -> Agent

@external(erlang, "arc_rt_collections_ffi", "union")
pub fn union(a: Table, b: Table) -> Table

/// in the order of the smaller one, and of the first when they are as big
@external(erlang, "arc_rt_collections_ffi", "intersection")
pub fn intersection(a: Table, b: Table) -> Table

@external(erlang, "arc_rt_collections_ffi", "difference")
pub fn difference(a: Table, b: Table) -> Table

@external(erlang, "arc_rt_collections_ffi", "symmetric_difference")
pub fn symmetric_difference(a: Table, b: Table) -> Table

/// whether all of the first is in the second
@external(erlang, "arc_rt_collections_ffi", "is_within")
pub fn is_within(a: Table, b: Table) -> Bool

/// whether they have nothing in common
@external(erlang, "arc_rt_collections_ffi", "is_apart")
pub fn is_apart(a: Table, b: Table) -> Bool
