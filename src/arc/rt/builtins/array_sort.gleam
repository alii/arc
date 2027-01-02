import arc/rt/builtins/array.{
  type HoleMode, SkipHoles, VisitHoles, alloc_array, delete_trailing,
  dense_snapshot, generic_set_index, get_index_if_present, hole_is_inherited,
  not_a_function, require_array, with_plain_elements, within_budget,
}
import arc/rt/builtins/helpers
import arc/rt/builtins/sorting.{Sorted, Unsorted}
import arc/rt/elements
import arc/rt/types.{
  type Agent, type Handle, type JsElements, type JsVal, KUndef, classify,
  mk_undefined,
}
import arc/rt/val as rt_val
import gleam/bool
import gleam/list
import gleam/option.{type Option, None, Some}

pub fn sort(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use comparefn, st <- with_comparefn(st, args)
  use this, h, length, st <- require_array(st, this)
  use <- within_budget(st, length)
  sort_with(st, h, length, this, sorter(comparefn))
}

fn sorter(
  comparefn: Option(JsVal),
) -> fn(Agent, List(JsVal)) -> #(List(JsVal), Agent) {
  case comparefn {
    None -> sort_by_text
    Some(cmp) -> fn(st, items) { sorting.by_comparator(st, items, cmp) }
  }
}

fn with_comparefn(
  st: Agent,
  args: List(JsVal),
  cont: fn(Option(JsVal), Agent) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  let comparefn = helpers.first_arg_or_undefined(args)
  case classify(comparefn) {
    KUndef -> cont(None, st)
    _ -> {
      use comparefn <- helpers.require_callable(st, comparefn, fn() {
        not_a_function(st, comparefn)
      })
      cont(Some(comparefn), st)
    }
  }
}

fn sort_with(
  st: Agent,
  h: Handle,
  length: Int,
  this: JsVal,
  sort: fn(Agent, List(JsVal)) -> #(List(JsVal), Agent),
) -> #(JsVal, Agent) {
  let #(#(defined, undefs), st) =
    collect_sort_elements(st, this, length, SkipHoles)
  let #(sorted, st) = sort(st, defined)
  #(this, write_sort_result(st, h, and_undefined(sorted, undefs), length, 0))
}

fn and_undefined(values: List(JsVal), count: Int) -> List(JsVal) {
  use <- bool.guard(count == 0, values)
  list.append(values, list.repeat(mk_undefined(), count))
}

fn collect_sort_elements(
  st: Agent,
  this: JsVal,
  length: Int,
  hole_mode: HoleMode,
) -> #(#(List(JsVal), Int), Agent) {
  case dense_snapshot(st, this) {
    Some(#(els, proto)) ->
      case elements.dense_list(els, length) {
        Some(items) -> #(defined_items(items, length), st)
        None ->
          collect_sort_elements_snapshot(
            st,
            this,
            els,
            proto,
            length,
            0,
            [],
            0,
            hole_mode,
          )
      }
    None -> collect_sort_elements_generic(st, this, length, 0, [], 0, hole_mode)
  }
}

fn defined_items(items: List(JsVal), length: Int) -> #(List(JsVal), Int) {
  use <- bool.guard(!list.any(items, rt_val.is_undef), #(items, 0))
  let defined = list.filter(items, fn(item) { !rt_val.is_undef(item) })
  #(defined, length - list.length(defined))
}

fn collect_sort_elements_snapshot(
  st: Agent,
  this: JsVal,
  els: JsElements,
  proto: Option(Handle),
  length: Int,
  idx: Int,
  acc: List(JsVal),
  undefs: Int,
  hole_mode: HoleMode,
) -> #(#(List(JsVal), Int), Agent) {
  case idx >= length {
    True -> #(#(list.reverse(acc), undefs), st)
    False ->
      case elements.get_option(els, idx) {
        Some(v) ->
          case classify(v) {
            KUndef ->
              collect_sort_elements_snapshot(
                st,
                this,
                els,
                proto,
                length,
                idx + 1,
                acc,
                undefs + 1,
                hole_mode,
              )
            _ ->
              collect_sort_elements_snapshot(
                st,
                this,
                els,
                proto,
                length,
                idx + 1,
                [v, ..acc],
                undefs,
                hole_mode,
              )
          }
        None -> {
          let #(inherited, st) = hole_is_inherited(st, proto, idx)
          case inherited {
            False ->
              collect_sort_elements_snapshot(
                st,
                this,
                els,
                proto,
                length,
                idx + 1,
                acc,
                case hole_mode {
                  VisitHoles -> undefs + 1
                  SkipHoles -> undefs
                },
                hole_mode,
              )
            True ->
              collect_sort_elements_generic(
                st,
                this,
                length,
                idx,
                acc,
                undefs,
                hole_mode,
              )
          }
        }
      }
  }
}

fn collect_sort_elements_generic(
  st: Agent,
  this: JsVal,
  length: Int,
  idx: Int,
  acc: List(JsVal),
  undefs: Int,
  hole_mode: HoleMode,
) -> #(#(List(JsVal), Int), Agent) {
  case idx >= length {
    True -> #(#(list.reverse(acc), undefs), st)
    False -> {
      let #(maybe_val, st) = get_index_if_present(st, this, idx)
      case maybe_val {
        None ->
          collect_sort_elements_generic(
            st,
            this,
            length,
            idx + 1,
            acc,
            case hole_mode {
              VisitHoles -> undefs + 1
              SkipHoles -> undefs
            },
            hole_mode,
          )
        Some(val) ->
          case classify(val) {
            KUndef ->
              collect_sort_elements_generic(
                st,
                this,
                length,
                idx + 1,
                acc,
                undefs + 1,
                hole_mode,
              )
            _ ->
              collect_sort_elements_generic(
                st,
                this,
                length,
                idx + 1,
                [val, ..acc],
                undefs,
                hole_mode,
              )
          }
      }
    }
  }
}

fn stringify_elements(
  st: Agent,
  values: List(JsVal),
  acc: List(#(String, JsVal)),
) -> #(List(#(String, JsVal)), Agent) {
  case values {
    [] -> #(list.reverse(acc), st)
    [val, ..rest] -> {
      let #(key, st) = sorting.text_key(st, val)
      stringify_elements(st, rest, [#(key, val), ..acc])
    }
  }
}

/// called by name from arc_interp_each_ffi too
pub fn write_sort_result(
  st: Agent,
  h: Handle,
  values: List(JsVal),
  length: Int,
  idx: Int,
) -> Agent {
  let dense = case idx == 0 {
    True -> {
      use _els, len <- with_plain_elements(st, h, length, 0, length)
      #(elements.from_list(values), len, Nil)
    }
    False -> None
  }
  case dense {
    Some(#(Nil, st)) -> st
    None ->
      case values {
        [val, ..rest] -> {
          let st = generic_set_index(st, h, idx, val)
          write_sort_result(st, h, rest, length, idx + 1)
        }
        [] -> delete_trailing(st, h, idx, length)
      }
  }
}

pub fn to_sorted(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use comparefn, st <- with_comparefn(st, args)
  use this, _h, length, st <- require_array(st, this)
  use <- within_budget(st, length)
  to_sorted_with(st, length, this, sorter(comparefn))
}

fn to_sorted_with(
  st: Agent,
  length: Int,
  this: JsVal,
  sort: fn(Agent, List(JsVal)) -> #(List(JsVal), Agent),
) -> #(JsVal, Agent) {
  let array_proto = st.realm.array.prototype
  let #(#(defined, undefs), st) =
    collect_sort_elements(st, this, length, VisitHoles)
  let #(sorted, st) = sort(st, defined)
  let values = and_undefined(sorted, undefs)
  alloc_array(st, length, elements.from_list(values), array_proto)
}

fn sort_by_text(st: Agent, items: List(JsVal)) -> #(List(JsVal), Agent) {
  case sorting.plain(items) {
    Sorted(sorted) -> #(sorted, st)
    Unsorted(items) -> {
      let #(pairs, st) = stringify_elements(st, items, [])
      #(sorting.by_text(pairs), st)
    }
  }
}
