import arc/internal/tree_array
import arc/rt/limits
import arc/rt/types.{
  type Agent, type Handle, type JsElements, type JsVal, Dense, NoElements,
  Shifted, Sparse,
}
import gleam/dict
import gleam/int
import gleam/list
import gleam/option.{type Option}

pub type OwnElement {
  Hit(JsVal)
  Miss
}

// own read of a plain array or arguments object, miss defers to [[get]]
@external(erlang, "arc_rt_elements_ffi", "own_element")
pub fn own_element(st: Agent, this: JsVal, idx: Int) -> OwnElement

/// what an array with nothing but its items holds, unless it has holes
@external(erlang, "arc_rt_elements_ffi", "plain_items")
pub fn plain_items(st: Agent, v: JsVal) -> Option(List(JsVal))

// all of a plain array or arguments object, when none is missing
@external(erlang, "arc_rt_elements_ffi", "arg_list")
pub fn arg_list(st: Agent, arr: JsVal) -> Option(List(JsVal))

/// every element of a typed array, when it has that many
@external(erlang, "arc_rt_typed_elements_ffi", "all")
pub fn of_typed_array(st: Agent, v: JsVal, length: Int) -> Option(List(JsVal))

/// The elements of an array of that length with nothing but its items and no holes. They
/// can go in another array as they are
@external(erlang, "arc_rt_elements_ffi", "whole")
pub fn whole(st: Agent, v: JsVal, length: Int) -> Option(JsElements)

/// All that such an array holds, going into arrays up to `depth` deep in it, the last one
/// first. None unless they are all like that
@external(erlang, "arc_rt_elements_ffi", "flat")
pub fn flat(st: Agent, v: JsVal, length: Int, depth: Int) -> Option(List(JsVal))

// The loops of the methods of arrays and typed arrays that take a callback. Each goes from idx towards end
// for as long as own_element would hit, and answers with where it got to

pub type Callback =
  fn(Agent, List(JsVal)) -> #(JsVal, Agent)

pub type FoundAt {
  Found(element: JsVal, index: Int)
  NotFound
}

@external(erlang, "arc_rt_elements_ffi", "each")
pub fn each(
  st: Agent,
  this: JsVal,
  from idx: Int,
  to end: Int,
  with call: Callback,
) -> #(Int, Agent)

@external(erlang, "arc_rt_elements_ffi", "map")
pub fn map(
  st: Agent,
  this: JsVal,
  from idx: Int,
  to end: Int,
  with call: Callback,
  onto acc: List(JsVal),
) -> #(Int, List(JsVal), Agent)

/// It got to `index` with `count` values in `acc`, the last one first. `left` is what the
/// callback gave for the element there, when that is for the caller to take apart
pub type FlatMapped {
  FlatMapped(
    index: Int,
    left: Option(JsVal),
    count: Int,
    acc: List(JsVal),
    st: Agent,
  )
}

@external(erlang, "arc_rt_elements_ffi", "flat_map")
pub fn flat_map(
  st: Agent,
  this: JsVal,
  from idx: Int,
  to end: Int,
  with call: Callback,
  count count: Int,
  onto acc: List(JsVal),
) -> FlatMapped

/// `acc` is what the callback gave for the elements before `index`, the last one first,
/// and `left` what it gave for that one, when that is no number
pub type Numbers {
  Numbers(index: Int, left: Option(JsVal), acc: List(JsVal), st: Agent)
}

/// map for a typed array
@external(erlang, "arc_rt_elements_ffi", "numbers")
pub fn numbers(
  st: Agent,
  this: JsVal,
  from idx: Int,
  to end: Int,
  with call: Callback,
) -> Numbers

@external(erlang, "arc_rt_elements_ffi", "filter")
pub fn filter(
  st: Agent,
  this: JsVal,
  from idx: Int,
  to end: Int,
  with call: Callback,
  onto acc: List(JsVal),
) -> #(Int, List(JsVal), Agent)

@external(erlang, "arc_rt_elements_ffi", "reduce")
pub fn reduce(
  st: Agent,
  this: JsVal,
  from idx: Int,
  to end: Int,
  by step: Int,
  with call: Callback,
  onto acc: JsVal,
) -> #(Int, JsVal, Agent)

@external(erlang, "arc_rt_elements_ffi", "until")
pub fn until(
  st: Agent,
  this: JsVal,
  from idx: Int,
  to end: Int,
  by step: Int,
  with call: Callback,
  is wanted: Bool,
) -> #(Int, FoundAt, Agent)

/// The first for which the callback, called with undefined where there is no element,
/// answers with something truthy. Unless `visit_gaps` it only goes to the first of those
@external(erlang, "arc_rt_elements_ffi", "find")
pub fn find(
  st: Agent,
  this: JsVal,
  from idx: Int,
  to end: Int,
  by step: Int,
  with call: Callback,
  visit_gaps visit_gaps: Bool,
) -> #(Int, FoundAt, Agent)

/// Where the gap ends that `idx` is in, or `idx` when it is in none or when someone
/// could tell that the elements there aren't asked for
@external(erlang, "arc_rt_elements_ffi", "after_gap")
pub fn after_gap(
  st: Agent,
  this: JsVal,
  from idx: Int,
  to end: Int,
  by step: Int,
) -> Int

/// whether nothing from `proto` up has the index, for all anyone could tell
@external(erlang, "arc_rt_elements_ffi", "lacks_index")
pub fn lacks_index(st: Agent, proto: Option(Handle), idx: Int) -> Bool

/// Goes on with an iterator, whose record is `walk`, for as long as it gives what an array
/// holds. Answers with the record, and the index, that it got to
@external(erlang, "arc_rt_elements_ffi", "from_array")
pub fn from_array(
  st: Agent,
  walk: walk,
  with call: Callback,
  onto acc: List(JsVal),
) -> #(walk, Int, List(JsVal), Agent)

/// The rest of such a walk, or all of one over a map, a set or a string, from the index
/// that it is at. Answers with what the callback gave, the last one first, and how many
@external(erlang, "arc_rt_elements_ffi", "from_walk")
pub fn from_walk(
  st: Agent,
  walk: walk,
  at idx: Int,
  with call: Callback,
  onto acc: List(JsVal),
) -> #(List(JsVal), Int, Agent)

/// the same with each value in front of what the callback gave for it
@external(erlang, "arc_rt_elements_ffi", "keyed_array")
pub fn keyed_array(
  st: Agent,
  walk: walk,
  with call: Callback,
) -> #(walk, Int, List(JsVal), Agent)

/// from_array by the indices of an object, where undefined stands for what isn't there
@external(erlang, "arc_rt_elements_ffi", "from_like")
pub fn from_like(
  st: Agent,
  this: JsVal,
  from idx: Int,
  to end: Int,
  with call: Callback,
  onto acc: List(JsVal),
) -> #(Int, List(JsVal), Agent)

/// whether an object neither has nor inherits any of its first `length` indices
@external(erlang, "arc_rt_elements_ffi", "has_none")
pub fn has_none(st: Agent, this: JsVal, length: Int) -> Bool

pub fn new() -> JsElements {
  NoElements
}

pub fn from_list(items: List(JsVal)) -> JsElements {
  case items {
    [] -> NoElements
    _ -> Dense(tree_array.from_list(items))
  }
}

pub fn get(elements: JsElements, i: Int) -> JsVal {
  get_option(elements, i) |> option.unwrap(types.mk_undefined())
}

pub fn get_option(elements: JsElements, i: Int) -> Option(JsVal) {
  case elements {
    NoElements -> option.None
    Dense(data) -> tree_array.get(i, data)
    Sparse(data) -> dict.get(data, i) |> option.from_result
    Shifted(offset:, slots:) -> tree_array.get(offset + i, slots)
  }
}

pub fn has(elements: JsElements, i: Int) -> Bool {
  option.is_some(get_option(elements, i))
}

// where the values go may change with how many slots each of them takes up
@external(erlang, "arc_rt_elements_ffi", "set")
pub fn set(elements: JsElements, i: Int, v: JsVal) -> JsElements

/// for a plain object with numbers as keys, which needs its own two to write and to
/// delete one
@external(erlang, "arc_rt_elements_ffi", "set_numbered")
pub fn set_numbered(elements: JsElements, i: Int, v: JsVal) -> JsElements

@external(erlang, "arc_rt_elements_ffi", "delete_numbered")
pub fn delete_numbered(elements: JsElements, i: Int) -> JsElements

/// each index with its value, in order
@external(erlang, "arc_rt_elements_ffi", "numbered")
pub fn numbered(elements: JsElements) -> List(#(Int, JsVal))

pub fn delete(elements: JsElements, i: Int) -> JsElements {
  case elements {
    NoElements -> NoElements
    Dense(data) -> Dense(tree_array.reset(i, data))
    Sparse(data) -> Sparse(dict.delete(data, i))
    Shifted(offset:, slots:) ->
      Shifted(offset, tree_array.reset(offset + i, slots))
  }
}

fn put_option(elements: JsElements, i: Int, val: Option(JsVal)) -> JsElements {
  case val {
    option.Some(v) -> set(elements, i, v)
    option.None -> delete(elements, i)
  }
}

fn from_offset(at: #(Int, tree_array.TreeArray(JsVal))) -> JsElements {
  case at {
    #(0, data) -> Dense(data)
    #(offset, slots) -> Shifted(offset:, slots:)
  }
}

fn dense_at(
  elements: JsElements,
) -> Option(#(Int, tree_array.TreeArray(JsVal))) {
  case elements {
    NoElements -> option.Some(#(0, tree_array.new()))
    Dense(data) -> option.Some(#(0, data))
    Shifted(offset:, slots:) -> option.Some(#(offset, slots))
    Sparse(_) -> option.None
  }
}

/// `items` in place of the `removed` elements from `start` on, in an array of
/// length `len`; the caller truncates after
pub fn splice(
  elements: JsElements,
  len: Int,
  start: Int,
  removed: Int,
  items: List(JsVal),
) -> JsElements {
  let added = list.length(items)
  let in_place = fn() {
    case added == removed {
      True -> elements
      False -> move_range(elements, start + removed, len, added - removed)
    }
    |> write_list(start, items)
  }
  case dense_at(elements) {
    option.Some(#(offset, data))
      if added != removed && len + added < limits.max_dense_index
    -> {
      case start, items {
        0, [] -> tree_array.drop_first(offset, data, removed) |> from_offset
        0, _ if removed == 0 ->
          tree_array.prepend(offset, data, items) |> from_offset
        _, _ ->
          case
            offset + start > tree_array.size(data)
            && { len - start - removed } * 8 < len
          {
            // few elements to move, and all of them holes past what is stored
            True -> in_place()
            False ->
              tree_array.splice(offset, data, start, removed, items)
              |> from_offset
          }
      }
    }
    _ -> in_place()
  }
}

/// the same for a new array, of elements without holes that another one keeps. It begins
/// with the first slot, so that it is as quick to read as any
pub fn spliced(
  elements: JsElements,
  len: Int,
  start: Int,
  removed: Int,
  items: List(JsVal),
) -> JsElements {
  case elements, start {
    Dense(data), 0 ->
      tree_array.splice(0, data, start, removed, items) |> from_offset
    _, _ -> splice(elements, len, start, removed, items)
  }
}

// signed delta, holes preserved, caller truncates after
pub fn move_range(
  elements: JsElements,
  from: Int,
  len: Int,
  delta: Int,
) -> JsElements {
  copy_within(elements, from, from + delta, len - from)
}

pub fn reverse_range(elements: JsElements, len: Int) -> JsElements {
  reverse_range_loop(elements, 0, len - 1)
}

fn reverse_range_loop(elements: JsElements, lo: Int, hi: Int) -> JsElements {
  case lo >= hi {
    True -> elements
    False -> {
      let lo_val = get_option(elements, lo)
      let hi_val = get_option(elements, hi)
      let elements = put_option(elements, lo, hi_val) |> put_option(hi, lo_val)
      reverse_range_loop(elements, lo + 1, hi - 1)
    }
  }
}

pub fn fill_range(
  elements: JsElements,
  start: Int,
  end: Int,
  val: JsVal,
) -> JsElements {
  case start >= end {
    True -> elements
    False -> fill_range(set(elements, start, val), start + 1, end, val)
  }
}

pub fn copy_within(
  elements: JsElements,
  from: Int,
  to: Int,
  count: Int,
) -> JsElements {
  case from < to {
    True -> copy_backward(elements, from + count - 1, to + count - 1, count)
    False -> copy_forward(elements, from, to, count)
  }
}

fn copy_forward(
  elements: JsElements,
  from: Int,
  to: Int,
  remaining: Int,
) -> JsElements {
  case remaining <= 0 {
    True -> elements
    False ->
      copy_forward(
        put_option(elements, to, get_option(elements, from)),
        from + 1,
        to + 1,
        remaining - 1,
      )
  }
}

fn copy_backward(
  elements: JsElements,
  from: Int,
  to: Int,
  remaining: Int,
) -> JsElements {
  case remaining <= 0 {
    True -> elements
    False ->
      copy_backward(
        put_option(elements, to, get_option(elements, from)),
        from - 1,
        to - 1,
        remaining - 1,
      )
  }
}

pub fn write_list(
  elements: JsElements,
  i: Int,
  vals: List(JsVal),
) -> JsElements {
  case vals, elements {
    [], _ -> elements
    _, NoElements if i == 0 -> from_list(vals)
    [v, ..rest], Dense(data) ->
      case
        tree_array.size(data) == i
        && i + list.length(vals) < limits.max_dense_index
      {
        True -> Dense(tree_array.append_list(data, vals))
        False -> write_list(set(elements, i, v), i + 1, rest)
      }
    [v, ..rest], _ -> write_list(set(elements, i, v), i + 1, rest)
  }
}

// count values from index from when every one is present
pub fn range_list(
  elements: JsElements,
  from: Int,
  count: Int,
) -> Option(List(JsVal)) {
  case elements {
    _ if count == 0 -> option.Some([])
    Dense(data) -> tree_array.range_list(data, from, count)
    Shifted(offset:, slots:) if from >= 0 ->
      tree_array.range_list(slots, offset + from, count)
    _ -> option.None
  }
}

// the first len values when every one is present
pub fn dense_list(elements: JsElements, len: Int) -> Option(List(JsVal)) {
  case elements {
    NoElements if len == 0 -> option.Some([])
    Dense(data) -> tree_array.dense_list(data, len)
    Shifted(offset:, slots:) if len >= 0 ->
      case tree_array.size(slots) - offset == len {
        True -> tree_array.range_list(slots, offset, len)
        False -> option.None
      }
    _ -> option.None
  }
}

pub fn indices(elements: JsElements) -> List(Int) {
  case elements {
    NoElements -> []
    Dense(data) ->
      tree_array.sparse_fold(fn(i, _v, acc) { [i, ..acc] }, [], data)
      |> list.reverse
    Sparse(data) -> dict.keys(data) |> list.sort(int.compare)
    Shifted(offset:, slots:) ->
      tree_array.sparse_fold(fn(i, _v, acc) { [i - offset, ..acc] }, [], slots)
      |> list.reverse
  }
}

pub fn truncate(elements: JsElements, new_len: Int) -> JsElements {
  case elements {
    NoElements -> NoElements
    Dense(data) ->
      case new_len >= tree_array.size(data) {
        True -> elements
        False -> Dense(tree_array.resize(data, new_len))
      }
    Sparse(data) -> Sparse(dict.filter(data, fn(idx, _v) { idx < new_len }))
    Shifted(..) if new_len == 0 -> NoElements
    Shifted(offset:, slots:) ->
      case offset + new_len >= tree_array.size(slots) {
        True -> elements
        False -> Shifted(offset, tree_array.resize(slots, offset + new_len))
      }
  }
}
