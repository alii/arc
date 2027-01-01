import arc/bytecode/names
import arc/internal/ordered_entries
import arc/rt/builtins/common
import arc/rt/builtins/helpers.{first_arg_or_undefined, two_args_or_undefined}
import arc/rt/builtins/iter_protocol
import arc/rt/builtins/realm_ops
import arc/rt/call as rt_call
import arc/rt/elements
import arc/rt/gc as rt_gc
import arc/rt/iteration.{Observable, when_observable}
import arc/rt/obj as rt_obj
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type BuiltinPair, type Handle, type JsVal, type MapIterKind,
  type MapKey, type MapNative, type ObjKind, KNull, KUndef, MapClear,
  MapConstructor, MapDelete, MapEntries, MapForEach, MapGet, MapGetOrInsert,
  MapGetOrInsertComputed, MapGetSize, MapGroupBy, MapHas, MapIterEntries,
  MapIterKeys, MapIterValues, MapIterator, MapKeys, MapN, MapObj, MapSet,
  MapValues, SObject, classify, js_to_map_key, map_key_to_js, mk_bool, mk_int,
  mk_object, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/list
import gleam/option.{type Option, None, Some}

pub fn init(
  st: Agent,
  object_proto: Handle,
  fn_proto: Handle,
) -> #(BuiltinPair, Agent) {
  let #(proto_methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("get", MapN(MapGet), 1),
      #("set", MapN(MapSet), 2),
      #("has", MapN(MapHas), 1),
      #("delete", MapN(MapDelete), 1),
      #("clear", MapN(MapClear), 0),
      #("forEach", MapN(MapForEach), 1),
      #("keys", MapN(MapKeys), 0),
      #("values", MapN(MapValues), 0),
      #("getOrInsert", MapN(MapGetOrInsert), 2),
      #("getOrInsertComputed", MapN(MapGetOrInsertComputed), 2),
    ])
  let #(statics, st) =
    common.alloc_methods(st, fn_proto, [#("groupBy", MapN(MapGroupBy), 2)])
  let #(entries_h, st) =
    common.alloc_rooted_native_fn(st, fn_proto, MapN(MapEntries), "entries", 0)
  let #(entries_prop, st) = rt_store.builtin_property(st, mk_object(entries_h))
  let #(size_props, st) =
    common.alloc_getters(st, fn_proto, [#("size", MapN(MapGetSize))])
  let proto_props =
    list.flatten([size_props, [#("entries", entries_prop)], proto_methods])
  let #(bt, st) =
    common.init_type(
      st,
      object_proto,
      fn_proto,
      proto_props,
      fn(_) { MapN(MapConstructor) },
      "Map",
      0,
      statics,
    )
  let st = common.add_string_tag(st, bt.prototype, "Map")
  // @@iterator is the same function object as entries
  let #(iter_prop, st) = common.restamp(st, entries_prop)
  let st =
    common.add_symbol_property(
      st,
      bt.prototype,
      names.symbol_iterator,
      iter_prop,
    )
  #(bt, st)
}

pub fn dispatch(
  st: Agent,
  n: MapNative,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case n {
    MapConstructor ->
      rt_val.throw_type_error(st, "Constructor Map requires 'new'")
    MapGroupBy -> map_group_by(st, args)
    MapGet -> map_get(st, this, args)
    MapSet -> map_set(st, this, args)
    MapHas -> map_has(st, this, args)
    MapDelete -> map_delete(st, this, args)
    MapClear -> map_clear(st, this)
    MapForEach -> map_for_each(st, this, args)
    MapGetSize -> map_get_size(st, this)
    MapKeys -> map_iterator(st, this, "keys", MapIterKeys)
    MapValues -> map_iterator(st, this, "values", MapIterValues)
    MapEntries -> map_iterator(st, this, "entries", MapIterEntries)
    MapGetOrInsert -> map_get_or_insert(st, this, args)
    MapGetOrInsertComputed -> map_get_or_insert_computed(st, this, args)
  }
}

pub fn dispatch_construct(
  st: Agent,
  n: MapNative,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  case n {
    MapConstructor -> map_constructor(st, args, new_target)
    _ -> rt_val.throw_type_error(st, "not a constructor")
  }
}

fn map_constructor(
  st: Agent,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  let #(proto, st) =
    rt_call.get_prototype_from_constructor(st, new_target, fn(r) {
      r.map.prototype
    })
  let iterable = first_arg_or_undefined(args)
  let plain = case iteration.engine_method(st, proto, names.set, MapN(MapSet)) {
    Some(_) -> iteration.entries(st, iterable)
    None -> Observable
  }
  use <- when_observable(plain, fn(st, entries) {
    let entries =
      list.map(entries, fn(entry) { #(js_to_map_key(entry.0), entry.1) })
      |> ordered_entries.from_list
    realm_ops.alloc_object(st, MapObj(entries:), proto)
  })
  let #(map_h, st) =
    realm_ops.alloc_object(st, MapObj(entries: ordered_entries.new()), proto)
  let map = mk_object(map_h)
  case classify(iterable) {
    KUndef | KNull -> #(map_h, st)
    _ -> {
      let #(adder, st) = rt_obj.get_prop(st, map, names.set)
      case rt_val.is_callable(st, adder) {
        False ->
          rt_val.throw_type_error(st, "'set' property of Map is not a function")
        True -> {
          let #(_map, st) =
            iter_protocol.add_entries_from_iterable(st, map, iterable, adder)
          #(map_h, st)
        }
      }
    }
  }
}

fn map_group_by(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(items, callback) = two_args_or_undefined(args)
  let items = rt_val.require_object_coercible(st, items)
  use callback <- helpers.require_callable(st, callback, fn() {
    "Map.groupBy callback is not callable"
  })
  let call = rt_call.prepare_call(st, callback, mk_undefined())
  let #(walk, st) = iter_protocol.walk(st, items)
  let #(#(held, _steps), st) = {
    use st, held, item, k <- iter_protocol.walk_through(st, walk, adds: 2)
    let #(key, st) = call(st, [item, mk_int(k)])
    #([item, key, ..held], st)
  }
  let groups = helpers.grouped(held, js_to_map_key)
  let #(entries, st) = {
    use #(entries, st), #(key, members) <- list.fold(groups, #([], st))
    let #(arr, st) = realm_ops.new_array(st, members)
    #([#(key, arr), ..entries], st)
  }
  let entries = ordered_entries.from_list(list.reverse(entries))
  let #(map_h, st) =
    realm_ops.alloc_object(st, MapObj(entries:), st.realm.map.prototype)
  #(mk_object(map_h), st)
}

fn map_get(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let key_arg = first_arg_or_undefined(args)
  use map <- require_map(st, this, "get")
  let map_key = js_to_map_key(key_arg)
  let result =
    ordered_entries.get(read_map_store(st, map), map_key)
    |> option.unwrap(mk_undefined())
  #(result, st)
}

/// the size getter on a real Map
pub fn plain_size(st: Agent, this: JsVal) -> Option(JsVal) {
  use entries <- option.map(entries_of(st, this))
  mk_int(ordered_entries.size(entries))
}

fn entries_of(
  st: Agent,
  v: JsVal,
) -> Option(ordered_entries.OrderedEntries(MapKey, JsVal)) {
  case classify(v) {
    types.KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: MapObj(entries:), ..) -> Some(entries)
        _ -> None
      }
    _ -> None
  }
}

fn map_set(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(key_arg, val_arg) = two_args_or_undefined(args)
  use map <- require_map(st, this, "set")
  let store = read_map_store(st, map)
  let map_key = js_to_map_key(key_arg)
  let store = ordered_entries.insert(store, map_key, val_arg)
  let st = update_map_data(st, map, store)
  #(this, st)
}

fn map_get_or_insert(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let #(key_arg, val_arg) = two_args_or_undefined(args)
  use map <- require_map(st, this, "getOrInsert")
  let store = read_map_store(st, map)
  let map_key = js_to_map_key(key_arg)
  case ordered_entries.get(store, map_key) {
    Some(existing) -> #(existing, st)
    None -> {
      let st =
        update_map_data(
          st,
          map,
          ordered_entries.insert(store, map_key, val_arg),
        )
      #(val_arg, st)
    }
  }
}

fn map_get_or_insert_computed(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let #(key_arg, callback) = two_args_or_undefined(args)
  use map <- require_map(st, this, "getOrInsertComputed")
  use callback <- helpers.require_callable(st, callback, fn() {
    rt_val.type_of(st, callback) <> " is not a function"
  })
  let map_key = js_to_map_key(key_arg)
  case ordered_entries.get(read_map_store(st, map), map_key) {
    Some(existing) -> #(existing, st)
    None -> {
      let #(value, st) =
        rt_call.call(st, callback, mk_undefined(), [
          map_key_to_js(map_key),
        ])
      let store =
        ordered_entries.insert(read_map_store(st, map), map_key, value)
      #(value, update_map_data(st, map, store))
    }
  }
}

fn map_has(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let key_arg = first_arg_or_undefined(args)
  use map <- require_map(st, this, "has")
  let map_key = js_to_map_key(key_arg)
  #(mk_bool(ordered_entries.has(read_map_store(st, map), map_key)), st)
}

fn map_delete(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let key_arg = first_arg_or_undefined(args)
  use map <- require_map(st, this, "delete")
  let store = read_map_store(st, map)
  let map_key = js_to_map_key(key_arg)
  case ordered_entries.delete(store, map_key) {
    #(False, _store) -> #(mk_bool(False), st)
    #(True, store) -> {
      let st = update_map_data(st, map, store)
      #(mk_bool(True), st)
    }
  }
}

fn map_clear(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  use map <- require_map(st, this, "clear")
  let store = read_map_store(st, map)
  let st = update_map_data(st, map, ordered_entries.clear(store))
  #(mk_undefined(), st)
}

fn map_for_each(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(cb, this_arg) = two_args_or_undefined(args)
  // the brand check runs before the callable check, which is observable
  use map <- require_map(st, this, "forEach")
  use cb <- helpers.require_callable(st, cb, fn() {
    rt_val.type_of(st, cb) <> " is not a function"
  })
  let call = rt_call.prepare_call(st, cb, this_arg)
  map_for_each_loop(st, map, 0, call, this, rt_gc.watch(st))
}

/// the rest of forEach from a cursor on. Called by name from arc_interp_each_ffi
pub fn for_each_from(
  st: Agent,
  map: Handle,
  cursor: Int,
  call: elements.Callback,
) -> #(JsVal, Agent) {
  let handle = MapHandle(handle: map)
  map_for_each_loop(st, handle, cursor, call, mk_object(map), rt_gc.watch(st))
}

// the store is read again each step, so entries added on the way are seen
fn map_for_each_loop(
  st: Agent,
  map: MapHandle,
  cursor: Int,
  call: elements.Callback,
  map_this: JsVal,
  watch: rt_gc.Watch,
) -> #(JsVal, Agent) {
  case ordered_entries.next_from(read_map_store(st, map), cursor) {
    None -> #(mk_undefined(), st)
    Some(#(next_cursor, key, val)) -> {
      let #(_result, st) = call(st, [val, map_key_to_js(key), map_this])
      let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
      map_for_each_loop(st, map, next_cursor, call, map_this, watch)
    }
  }
}

fn map_get_size(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  use map <- require_map(st, this, "size")
  #(mk_int(ordered_entries.size(read_map_store(st, map))), st)
}

fn map_iterator(
  st: Agent,
  this: JsVal,
  method: String,
  kind: MapIterKind,
) -> #(JsVal, Agent) {
  use map <- require_map(st, this, method)
  let #(iter_h, st) =
    realm_ops.alloc_object(
      st,
      MapIterator(target: map.handle, index: 0, kind:),
      st.realm.map_iter_proto,
    )
  #(mk_object(iter_h), st)
}

type MapHandle {
  MapHandle(handle: Handle)
}

fn require_map(
  st: Agent,
  this: JsVal,
  method: String,
  cont: fn(MapHandle) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  use _nil, h <- helpers.require_brand(
    st,
    this,
    fn() {
      "Method Map.prototype." <> method <> " called on incompatible receiver"
    },
    map_brand_of,
  )
  cont(MapHandle(h))
}

fn map_brand_of(kind: ObjKind) -> Option(Nil) {
  case kind {
    MapObj(..) -> Some(Nil)
    _ -> None
  }
}

fn read_map_store(
  st: Agent,
  map: MapHandle,
) -> ordered_entries.OrderedEntries(MapKey, JsVal) {
  let assert SObject(kind: MapObj(entries:), ..) =
    rt_store.cell_get(st, map.handle)
    as "map: MapHandle does not point at a Map cell"
  entries
}

fn update_map_data(
  st: Agent,
  map: MapHandle,
  entries: ordered_entries.OrderedEntries(MapKey, JsVal),
) -> Agent {
  rt_store.cell_update(st, map.handle, fn(cell) {
    let assert SObject(..) = cell
    SObject(..cell, kind: MapObj(entries:))
  })
}
