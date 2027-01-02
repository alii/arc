import arc/bytecode/names
import arc/rt/abstract_ops as rt_abstract_ops
import arc/rt/builtins/array.{
  alloc_array, generic_set_length, not_a_function, within_budget,
  write_species_element,
}
import arc/rt/builtins/helpers
import arc/rt/builtins/iter_protocol
import arc/rt/builtins/realm_ops
import arc/rt/call as rt_call
import arc/rt/elements
import arc/rt/gc as rt_gc
import arc/rt/iteration.{Observable, when_observable}
import arc/rt/obj as rt_obj
import arc/rt/types.{
  type Agent, type Handle, type JsVal, KHandle, KNull, KUndef, classify, mk_int,
  mk_object, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/list
import gleam/option.{None, Some}

type FromTarget {
  // made at the end from what is held until then
  FreshArray
  Constructed(target: Handle)
}

fn from_target(
  st: Agent,
  ctor: JsVal,
  ctor_args: List(JsVal),
) -> #(FromTarget, Agent) {
  case classify(ctor) {
    KHandle(h) if h != st.realm.array.constructor ->
      case rt_call.is_constructor(st, ctor) {
        True -> {
          let #(a, st) = rt_call.construct(st, ctor, ctor_args, ctor)
          #(Constructed(a), st)
        }
        False -> #(FreshArray, st)
      }
    _ -> #(FreshArray, st)
  }
}

fn from_put(
  st: Agent,
  t: FromTarget,
  held: List(JsVal),
  idx: Int,
  v: JsVal,
) -> #(List(JsVal), Agent) {
  case t {
    FreshArray -> #([v, ..held], st)
    Constructed(target) -> #(held, write_species_element(st, target, idx, v))
  }
}

fn from_finish(
  st: Agent,
  t: FromTarget,
  held: List(JsVal),
  len: Int,
) -> #(JsVal, Agent) {
  case t {
    FreshArray -> {
      let array_proto = st.realm.array.prototype
      alloc_array(st, len, elements.from_list(list.reverse(held)), array_proto)
    }
    Constructed(target) -> {
      let st = generic_set_length(st, target, len)
      #(mk_object(target), st)
    }
  }
}

pub fn from(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(items, map_fn, this_arg) = helpers.three_args_or_undefined(args)
  case classify(map_fn) {
    KUndef -> {
      // a plain array or a string under the intrinsic constructor is spread
      let plain = case is_array_constructor(st, this) {
        True -> iteration.values(st, items)
        False -> Observable
      }
      use <- when_observable(plain, realm_ops.new_array)
      from_items(st, this, items, AsTheyAre)
    }
    _ -> {
      use map_fn <- helpers.require_callable(st, map_fn, fn() {
        not_a_function(st, map_fn)
      })
      let call = rt_call.prepare_call(st, map_fn, this_arg)
      from_items(st, this, items, Through(call))
    }
  }
}

type Mapping {
  AsTheyAre
  Through(call: elements.Callback)
}

fn mapped(st: Agent, mapping: Mapping, v: JsVal, idx: Int) -> #(JsVal, Agent) {
  case mapping {
    AsTheyAre -> #(v, st)
    Through(call:) -> call(st, [v, mk_int(idx)])
  }
}

fn is_array_constructor(st: Agent, ctor: JsVal) -> Bool {
  case classify(ctor) {
    KHandle(h) -> h == st.realm.array.constructor
    _ -> False
  }
}

fn from_items(
  st: Agent,
  ctor: JsVal,
  items: JsVal,
  mapping: Mapping,
) -> #(JsVal, Agent) {
  let unseen = case is_array_constructor(st, ctor) {
    True -> iter_protocol.unseen_walk(st, items)
    False -> None
  }
  case unseen {
    Some(#(walk, st)) -> from_walk(st, walk, mapping, FreshArray)
    None -> from_seen(st, ctor, items, mapping)
  }
}

fn from_seen(
  st: Agent,
  ctor: JsVal,
  items: JsVal,
  mapping: Mapping,
) -> #(JsVal, Agent) {
  case classify(items) {
    KNull | KUndef ->
      rt_val.throw_type_error(
        st,
        "Cannot create array from " <> rt_val.type_of(st, items),
      )
    _ -> {
      let #(iter_method, st) = rt_obj.get_prop(st, items, names.symbol_iterator)
      case classify(iter_method) {
        KUndef | KNull -> {
          let #(length, st) = rt_abstract_ops.length_of_array_like(st, items)
          use <- within_budget(st, length)
          let #(target, st) = from_target(st, ctor, [mk_int(length)])
          let #(idx, held, st) = case target, mapping {
            FreshArray, Through(call:) ->
              elements.from_like(st, items, 0, length, call, [])
            FreshArray, AsTheyAre ->
              case elements.has_none(st, items, length) {
                True -> #(length, list.repeat(mk_undefined(), length), st)
                False -> #(0, [], st)
              }
            Constructed(_), _ -> #(0, [], st)
          }
          let watch = rt_gc.watch(st)
          from_array_like(st, items, idx, length, mapping, target, held, watch)
        }
        _ -> {
          use m <- helpers.require_callable(st, iter_method, fn() {
            not_a_function(st, iter_method)
          })
          let #(target, st) = from_target(st, ctor, [])
          let #(rec, st) = iter_protocol.get_iterator_from_method(st, items, m)
          from_walk(st, iter_protocol.walk_from(rec), mapping, target)
        }
      }
    }
  }
}

fn from_walk(
  st: Agent,
  walk: iter_protocol.Walk,
  mapping: Mapping,
  target: FromTarget,
) -> #(JsVal, Agent) {
  case target, mapping, iter_protocol.record_of(walk) {
    FreshArray, AsTheyAre, Some(rec) -> {
      let #(values, st) = iter_protocol.iterator_to_list(st, rec)
      realm_ops.new_array(st, values)
    }
    _, _, _ -> from_steps(st, walk, mapping, target)
  }
}

/// goes on for what calls the function itself up to `idx`, whose results are `held`
pub fn from_walk_on(
  st: Agent,
  walk: iter_protocol.Walk,
  idx: Int,
  call: elements.Callback,
  held: List(JsVal),
) -> #(JsVal, Agent) {
  let #(held, len, st) =
    elements.from_walk(st, walk, at: idx, with: call, onto: held)
  from_finish(st, FreshArray, held, len)
}

/// the same for an object that has a length and no iterator
pub fn from_like_on(
  st: Agent,
  items: JsVal,
  idx: Int,
  length: Int,
  call: elements.Callback,
  held: List(JsVal),
) -> #(JsVal, Agent) {
  let watch = rt_gc.watch(st)
  from_array_like(
    st,
    items,
    idx,
    length,
    Through(call),
    FreshArray,
    held,
    watch,
  )
}

fn from_steps(
  st: Agent,
  walk: iter_protocol.Walk,
  mapping: Mapping,
  target: FromTarget,
) -> #(JsVal, Agent) {
  let #(held, len, st) = case target, mapping, iter_protocol.record_of(walk) {
    FreshArray, Through(call:), None -> {
      let #(walk, idx, held, st) = elements.from_array(st, walk, call, [])
      elements.from_walk(st, walk, at: idx, with: call, onto: held)
    }
    _, _, _ -> {
      let #(#(held, len), st) = {
        use st, held, item, k <- iter_protocol.walk_through(st, walk, adds: 1)
        let #(v, st) = mapped(st, mapping, item, k)
        from_put(st, target, held, k, v)
      }
      #(held, len, st)
    }
  }
  from_finish(st, target, held, len)
}

fn from_array_like(
  st: Agent,
  items: JsVal,
  idx: Int,
  length: Int,
  mapping: Mapping,
  target: FromTarget,
  held: List(JsVal),
  watch: rt_gc.Watch,
) -> #(JsVal, Agent) {
  case idx >= length {
    True -> from_finish(st, target, held, length)
    False -> {
      let #(elem, st) = rt_abstract_ops.get_index(st, items, idx)
      let #(v, st) = mapped(st, mapping, elem, idx)
      let #(held, st) = from_put(st, target, held, idx, v)
      let idx = idx + 1
      let #(watch, st) = rt_gc.between_calls(st, watch, held:, count: idx)
      from_array_like(st, items, idx, length, mapping, target, held, watch)
    }
  }
}

pub fn of(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let len = list.length(args)
  let #(target, st) = from_target(st, this, [mk_int(len)])
  case target {
    FreshArray -> realm_ops.new_array(st, args)
    Constructed(_) -> {
      let #(held, st) =
        list.index_fold(args, #([], st), fn(acc, item, k) {
          let #(held, st) = acc
          from_put(st, target, held, k, item)
        })
      from_finish(st, target, held, len)
    }
  }
}
