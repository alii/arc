//// What Promise.all and its like wait for, when every step from the promises given
//// to the one returned is the engine's own and so needs no function objects

import arc/bytecode/key
import arc/bytecode/names
import arc/internal/tree_array.{type TreeArray}
import arc/rt/builtins/common
import arc/rt/integrity
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type GatherKind, type Handle, type JsVal, ArrayObj, Dense,
  GatherErrors, GatherOutcomes, GatherValues, NoStack, SGather, SObject,
  mk_object, mk_string, mk_undefined,
}
import gleam/bool
import gleam/list

pub type Gathered {
  Waiting
  Fulfil(promise: Handle, value: JsVal)
  Reject(promise: Handle, reason: JsVal)
}

pub fn new(
  st: Agent,
  kind: GatherKind,
  promise: Handle,
  count: Int,
) -> #(Handle, Agent) {
  let values = tree_array.from_list(list.repeat(mk_undefined(), count))
  rt_store.cell_new(st, SGather(kind:, promise:, remaining: count, values:))
}

// the promise at index has settled, and never does again
pub fn add(
  st: Agent,
  gather: Handle,
  index: Int,
  fulfilled: Bool,
  value: JsVal,
) -> #(Gathered, Agent) {
  let assert SGather(kind:, promise:, remaining:, values:) =
    rt_store.cell_get(st, gather)
  use <- bool.lazy_guard(!fulfilled && kind == GatherValues, fn() {
    #(Reject(promise:, reason: value), st)
  })
  let #(value, st) = case kind {
    GatherOutcomes -> settled_record(st, fulfilled:, value:)
    GatherValues | GatherErrors -> #(value, st)
  }
  let values = tree_array.set(index, value, values)
  let remaining = remaining - 1
  let st =
    rt_store.cell_set(st, gather, SGather(kind:, promise:, remaining:, values:))
  case remaining {
    0 -> finish(st, kind, promise, values)
    _ -> #(Waiting, st)
  }
}

/// add for several that were fulfilled, in any order
pub fn add_all(
  st: Agent,
  gather: Handle,
  added: List(#(Int, JsVal)),
) -> #(Gathered, Agent) {
  let assert SGather(kind:, promise:, remaining:, values:) =
    rt_store.cell_get(st, gather)
  let #(values, st) =
    list.fold(added, #(values, st), fn(acc, one) {
      let #(values, st) = acc
      let #(index, value) = one
      let #(value, st) = case kind {
        GatherOutcomes -> settled_record(st, fulfilled: True, value:)
        GatherValues | GatherErrors -> #(value, st)
      }
      #(tree_array.set(index, value, values), st)
    })
  let remaining = remaining - list.length(added)
  let st =
    rt_store.cell_set(st, gather, SGather(kind:, promise:, remaining:, values:))
  case remaining {
    0 -> finish(st, kind, promise, values)
    _ -> #(Waiting, st)
  }
}

pub fn of_none(
  st: Agent,
  kind: GatherKind,
  promise: Handle,
) -> #(Gathered, Agent) {
  finish(st, kind, promise, tree_array.new())
}

fn finish(
  st: Agent,
  kind: GatherKind,
  promise: Handle,
  values: TreeArray(JsVal),
) -> #(Gathered, Agent) {
  let #(array, st) = array_of(st, values)
  case kind {
    GatherErrors -> {
      let #(error, st) = aggregate_error(st, array)
      #(Reject(promise:, reason: error), st)
    }
    GatherValues | GatherOutcomes -> #(Fulfil(promise:, value: array), st)
  }
}

fn array_of(st: Agent, values: TreeArray(JsVal)) -> #(JsVal, Agent) {
  let #(h, st) =
    rt_store.cell_new(
      st,
      SObject(
        kind: ArrayObj(tree_array.size(values)),
        proto: st.realm.shared.array_proto,
        props: prop_map.new(),
        elements: Dense(values),
        extensible: integrity.True,
      ),
    )
  #(mk_object(h), st)
}

pub fn settled_record(
  st: Agent,
  fulfilled fulfilled: Bool,
  value value: JsVal,
) -> #(JsVal, Agent) {
  let #(status, field) = case fulfilled {
    True -> #("fulfilled", "value")
    False -> #("rejected", "reason")
  }
  let #(obj_h, st) =
    common.alloc_plain_object(st, st.realm.object.prototype, [
      #("status", mk_string(status)),
      #(field, value),
    ])
  #(mk_object(obj_h), st)
}

pub fn aggregate_error(st: Agent, errors: JsVal) -> #(JsVal, Agent) {
  let #(message, st) =
    rt_store.builtin_property(st, mk_string("All promises were rejected"))
  let #(errors, st) = rt_store.builtin_property(st, errors)
  let #(h, st) =
    common.alloc_error_object(
      st,
      st.realm.aggregate_error.prototype,
      prop_map.new()
        |> prop_map.insert(names.message, message)
        |> prop_map.insert(key.named("errors"), errors),
      NoStack,
    )
  #(mk_object(h), st)
}
