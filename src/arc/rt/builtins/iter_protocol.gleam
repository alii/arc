import arc/bytecode/error_kind.{TypeError}
import arc/bytecode/key.{Index}
import arc/bytecode/names
import arc/internal/ordered_entries
import arc/rt/async as rt_async
import arc/rt/call.{NormalCompletion, ThrowCompletion, call, try_call} as rt_call
import arc/rt/elements
import arc/rt/obj as rt_obj
import arc/rt/prop_map.{type PropMap}
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Cell, type Handle, type IteratorRecord, type JsElements,
  type JsVal, type Property, ArrayObj, AsyncFromSyncIterator, DataProperty,
  IteratorRecord, KHandle, KNull, KStr, KUndef, MapIterEntries, MapIterKeys,
  MapIterValues, MapIterator, MapObj, SObject, SetIterEntries, SetIterValues,
  SetIterator, SetObj, StringIterator, StringKey, SymbolKey, classify,
  map_key_to_js, mk_int, mk_object, mk_string, mk_undefined, plain_object,
  symbol_async_iterator, symbol_iterator,
}
import arc/rt/utf8
import arc/rt/val.{is_callable} as rt_val
import gleam/list
import gleam/option.{type Option, None, Some}

// which result every/some style consumers look for
pub type Quantifier {
  Every
  AtLeastOne
}

// §7.4.9, next is read once and cached
pub fn get_iterator_direct(
  st: Agent,
  obj: JsVal,
  non_object_msg: String,
) -> #(IteratorRecord, Agent) {
  case rt_val.is_object(obj) {
    True -> {
      let #(next, st) = rt_obj.get_prop(st, obj, StringKey(names.next))
      #(IteratorRecord(iterator: obj, next_method: next), st)
    }
    False -> rt_val.throw_type_error(st, non_object_msg)
  }
}

// §7.4.3 sync
pub fn get_iterator_sync(st: Agent, obj: JsVal) -> #(IteratorRecord, Agent) {
  let #(method, st) = rt_obj.get_prop(st, obj, SymbolKey(symbol_iterator))
  case is_callable(st, method) {
    False ->
      rt_val.throw_type_error(st, rt_val.type_of(st, obj) <> " is not iterable")
    True -> get_iterator_from_method(st, obj, method)
  }
}

// §7.4.4
pub fn get_iterator_from_method(
  st: Agent,
  obj: JsVal,
  method: JsVal,
) -> #(IteratorRecord, Agent) {
  let #(iter, st) = call(st, method, obj, [])
  iterator_returned(st, iter)
}

// the rest of that, when iter is what the method returned
pub fn iterator_returned(st: Agent, iter: JsVal) -> #(IteratorRecord, Agent) {
  get_iterator_direct(
    st,
    iter,
    "Result of the Symbol.iterator method is not an object",
  )
}

// §7.4.3 async, falls back to wrapped sync iterator
pub fn get_iterator_async(st: Agent, obj: JsVal) -> #(IteratorRecord, Agent) {
  let #(method, st) = rt_obj.get_prop(st, obj, SymbolKey(symbol_async_iterator))
  case classify(method) {
    KUndef | KNull -> {
      let #(sync_method, st) =
        rt_obj.get_prop(st, obj, SymbolKey(symbol_iterator))
      case is_callable(st, sync_method) {
        False ->
          rt_val.throw_type_error(
            st,
            rt_val.type_of(st, obj) <> " is not async iterable",
          )
        True -> {
          let #(sync_rec, st) = get_iterator_from_method(st, obj, sync_method)
          create_async_from_sync(st, sync_rec)
        }
      }
    }
    _ ->
      case is_callable(st, method) {
        False ->
          rt_val.throw_type_error(
            st,
            rt_val.type_of(st, obj) <> " is not async iterable",
          )
        True -> get_iterator_from_method(st, obj, method)
      }
  }
}

const iterator_key = StringKey(names.iterator)

const next_key = StringKey(names.next)

// §27.1.6.1, proto must be %AsyncFromSyncIteratorPrototype%
pub fn create_async_from_sync(
  st: Agent,
  sync: IteratorRecord,
) -> #(IteratorRecord, Agent) {
  let #(sync_rec, st) = rt_obj.new_object(st, None)
  let #(_, st) =
    rt_obj.define_own_data(
      st,
      sync_rec,
      iterator_key,
      sync.iterator,
      writable: True,
      enumerable: True,
      configurable: True,
    )
  let #(_, st) =
    rt_obj.define_own_data(
      st,
      sync_rec,
      next_key,
      sync.next_method,
      writable: True,
      enumerable: True,
      configurable: True,
    )
  let #(wrapper_h, st) =
    rt_store.cell_new(
      st,
      plain_object(
        AsyncFromSyncIterator(sync_rec:),
        Some(st.realm.async_from_sync_proto),
        prop_map.new(),
      ),
    )
  let wrapper = mk_object(wrapper_h)
  let #(next, st) = rt_obj.get_prop(st, wrapper, StringKey(names.next))
  #(IteratorRecord(iterator: wrapper, next_method: next), st)
}

pub fn sync_iterator_record(st: Agent, sync_rec: Handle) -> IteratorRecord {
  case
    rt_obj.ordinary_own_property(st, sync_rec, iterator_key),
    rt_obj.ordinary_own_property(st, sync_rec, next_key)
  {
    Some(DataProperty(value: iterator, ..)),
      Some(DataProperty(value: next_method, ..))
    -> IteratorRecord(iterator:, next_method:)
    _, _ -> rt_val.throw_type_error(st, "not an Async-from-Sync Iterator")
  }
}

pub type PrimitiveHandling {
  IterateStrings
  RejectPrimitives
}

// §7.4.13
pub fn get_iterator_flattenable(
  st: Agent,
  obj: JsVal,
  handling: PrimitiveHandling,
  what: String,
) -> #(IteratorRecord, Agent) {
  let acceptable = case classify(obj), handling {
    KHandle(_), _ -> True
    KStr(_), IterateStrings -> True
    _, _ -> False
  }
  case acceptable {
    False -> rt_val.throw_type_error(st, what <> " is not an object")
    True -> {
      let #(method, st) = rt_obj.get_prop(st, obj, SymbolKey(symbol_iterator))
      let #(iter, st) = case classify(method) {
        KUndef | KNull -> #(obj, st)
        _ ->
          case is_callable(st, method) {
            False -> rt_val.throw_type_error(st, what <> " is not iterable")
            True -> call(st, method, obj, [])
          }
      }
      get_iterator_direct(st, iter, what <> " is not iterable")
    }
  }
}

// §7.4.6 prefix. only cont reads value
pub fn iterator_step_result(
  st: Agent,
  rec: IteratorRecord,
  cont: fn(JsVal, Bool, Agent) -> #(a, Agent),
) -> #(a, Agent) {
  let #(result, st) = call(st, rec.next_method, rec.iterator, [])
  use done, st <- read_done(st, result)
  cont(result, done, st)
}

fn read_done(
  st: Agent,
  result: JsVal,
  cont: fn(Bool, Agent) -> #(a, Agent),
) -> #(a, Agent) {
  case rt_val.is_object(result) {
    True -> {
      let #(done, st) = rt_obj.get_prop(st, result, StringKey(names.done))
      cont(rt_val.to_boolean(done), st)
    }
    False -> rt_val.throw_type_error(st, "Iterator result is not an object")
  }
}

// done and value of what a next method returned, for who reads value only until done
pub fn read_step(st: Agent, result: JsVal) -> #(#(Bool, JsVal), Agent) {
  use done, st <- read_done(st, result)
  case done {
    True -> #(#(True, mk_undefined()), st)
    False -> {
      let #(v, st) = rt_obj.get_prop(st, result, StringKey(names.value))
      #(#(False, v), st)
    }
  }
}

pub fn generator_step_value(
  st: Agent,
  generator: Handle,
) -> #(Option(JsVal), Agent) {
  case rt_async.gen_step(st, generator, mk_undefined()) {
    #(rt_async.Ends(_), st) -> #(None, st)
    #(rt_async.Yields(v), st) -> #(Some(v), st)
    #(rt_async.HandsOn(result), st) -> {
      let #(#(done, v), st) = read_step(st, result)
      case done {
        True -> #(None, st)
        False -> #(Some(v), st)
      }
    }
  }
}

// §7.4.8
pub fn iterator_step_value(
  st: Agent,
  rec: IteratorRecord,
) -> #(Option(JsVal), Agent) {
  case generator_of(st, rec.iterator, rec.next_method) {
    // nobody else would see the object its result came in
    Some(generator) -> generator_step_value(st, generator)
    None -> {
      use result, done, st <- iterator_step_result(st, rec)
      case done {
        True -> #(None, st)
        False -> {
          let #(v, st) = rt_obj.get_prop(st, result, StringKey(names.value))
          #(Some(v), st)
        }
      }
    }
  }
}

// the iterator, if it is a generator and the method the next of all generators
@external(erlang, "arc_rt_lang_ffi", "generator_of")
fn generator_of(st: Agent, iterator: JsVal, next: JsVal) -> Option(Handle)

// §7.4.6 done only, must not read value
pub fn iterator_step_done(st: Agent, rec: IteratorRecord) -> #(Bool, Agent) {
  use _result, done, st <- iterator_step_result(st, rec)
  #(done, st)
}

// §7.4.14
pub fn iterator_to_list(
  st: Agent,
  rec: IteratorRecord,
) -> #(List(JsVal), Agent) {
  case array_values_iterator(st, rec) {
    Some(iter_h) -> array_values_to_list(st, rec, iter_h, [])
    None ->
      case intrinsic_next(st, rec) {
        Some(#(next, iter_h)) -> native_to_list(st, rec, next, iter_h, [])
        None -> iterator_to_list_loop(st, rec, [])
      }
  }
}

fn native_to_list(
  st: Agent,
  rec: IteratorRecord,
  next: types.IteratorNative,
  iter_h: Handle,
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  case native_step(st, next, iter_h) {
    Some(#(Some(v), st)) -> native_to_list(st, rec, next, iter_h, [v, ..acc])
    Some(#(None, st)) -> #(list.reverse(acc), st)
    None ->
      case iterator_step_value(st, rec) {
        #(None, st) -> #(list.reverse(acc), st)
        #(Some(v), st) -> native_to_list(st, rec, next, iter_h, [v, ..acc])
      }
  }
}

fn iterator_to_list_loop(
  st: Agent,
  rec: IteratorRecord,
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  case iterator_step_value(st, rec) {
    #(None, st) -> #(list.reverse(acc), st)
    #(Some(v), st) -> iterator_to_list_loop(st, rec, [v, ..acc])
  }
}

fn array_values_iterator(st: Agent, rec: IteratorRecord) -> Option(Handle) {
  case classify(rec.next_method), classify(rec.iterator) {
    KHandle(next_h), KHandle(iter_h) ->
      case rt_store.cell_get(st, next_h), rt_store.cell_get(st, iter_h) {
        SObject(
          kind: types.NativeFn(
            token: types.IteratorN(types.ArrayIteratorNext),
            ..,
          ),
          ..,
        ),
          SObject(
            kind: types.ArrayIterator(kind: types.ArrayIterValues, ..),
            ..,
          )
        -> Some(iter_h)
        _, _ -> None
      }
    _, _ -> None
  }
}

// collects plain array elements until a hole or own prop
fn array_values_to_list(
  st: Agent,
  rec: IteratorRecord,
  iter_h: Handle,
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  let assert SObject(kind: types.ArrayIterator(target:, index:, kind:), ..) as iter_cell =
    rt_store.cell_get(st, iter_h)
  case index < 0 {
    True -> #(list.reverse(acc), st)
    False -> {
      let #(acc, stop) = case rt_store.cell_get(st, target) {
        SObject(kind: ArrayObj(length:), elements:, props:, ..) ->
          walk_elements(elements, props, index, length, acc)
        _ -> #(acc, index)
      }
      let st = case stop == index {
        True -> st
        False ->
          rt_store.cell_set(
            st,
            iter_h,
            SObject(
              ..iter_cell,
              kind: types.ArrayIterator(target:, index: stop, kind:),
            ),
          )
      }
      case iterator_step_value(st, rec) {
        #(None, st) -> #(list.reverse(acc), st)
        #(Some(v), st) -> array_values_to_list(st, rec, iter_h, [v, ..acc])
      }
    }
  }
}

fn walk_elements(
  els: JsElements,
  props: PropMap(Property),
  i: Int,
  length: Int,
  acc: List(JsVal),
) -> #(List(JsVal), Int) {
  case i < length {
    False -> #(acc, i)
    True ->
      case prop_map.has_key(props, Index(i)), elements.get_option(els, i) {
        False, Some(v) -> walk_elements(els, props, i + 1, length, [v, ..acc])
        _, _ -> #(acc, i)
      }
  }
}

// builtin next steps run no user code, so step in place
fn intrinsic_next(
  st: Agent,
  rec: IteratorRecord,
) -> Option(#(types.IteratorNative, Handle)) {
  case classify(rec.next_method), classify(rec.iterator) {
    KHandle(next_h), KHandle(iter_h) ->
      case rt_store.cell_get(st, next_h) {
        SObject(kind: types.NativeFn(token: types.IteratorN(next), ..), ..) ->
          Some(#(next, iter_h))
        _ -> None
      }
    _, _ -> None
  }
}

// none means caller takes the protocol step; never throws
pub fn native_step(
  st: Agent,
  next: types.IteratorNative,
  iter_h: Handle,
) -> Option(#(Option(JsVal), Agent)) {
  let cell = rt_store.cell_get(st, iter_h)
  case next, cell {
    types.ArrayIteratorNext, SObject(kind: types.ArrayIterator(..), ..) ->
      array_iterator_step(st, iter_h, cell)
    types.MapIteratorNext, SObject(kind: MapIterator(..), ..) ->
      Some(map_iterator_step(st, iter_h, cell))
    types.SetIteratorNext, SObject(kind: SetIterator(..), ..) ->
      Some(set_iterator_step(st, iter_h, cell))
    types.StringIteratorNext, SObject(kind: StringIterator(..), ..) ->
      Some(string_iterator_step(st, iter_h, cell))
    types.RegExpStringIteratorNext, _ -> match_all_step(st, iter_h, cell)
    _, _ -> None
  }
}

// by name, since it reaches this module through what it imports
@external(erlang, "arc@rt@builtins@regexp_symbol", "unwatched_step")
fn match_all_step(
  st: Agent,
  iter_h: Handle,
  cell: Cell,
) -> Option(#(Option(JsVal), Agent))

fn array_iterator_step(
  st: Agent,
  iter_h: Handle,
  cell: Cell,
) -> Option(#(Option(JsVal), Agent)) {
  case cell {
    SObject(kind: types.ArrayIterator(target:, index:, kind:), ..)
      if index >= 0
    ->
      case rt_store.cell_get(st, target) {
        SObject(kind: ArrayObj(length:), ..) if index >= length ->
          Some(#(
            None,
            rt_store.cell_set(
              st,
              iter_h,
              SObject(
                ..cell,
                kind: types.ArrayIterator(target:, index: -1, kind:),
              ),
            ),
          ))
        SObject(kind: ArrayObj(_), ..) -> {
          let out = case kind {
            types.ArrayIterKeys -> Some(#(mk_int(index), st))
            types.ArrayIterValues ->
              case elements.own_element(st, mk_object(target), index) {
                elements.Hit(v) -> Some(#(v, st))
                elements.Miss -> None
              }
            types.ArrayIterEntries ->
              case elements.own_element(st, mk_object(target), index) {
                elements.Hit(v) ->
                  Some(rt_obj.new_array(st, [mk_int(index), v]))
                elements.Miss -> None
              }
          }
          use #(v, st) <- option.map(out)
          let st =
            rt_store.cell_set(
              st,
              iter_h,
              SObject(
                ..cell,
                kind: types.ArrayIterator(target:, index: index + 1, kind:),
              ),
            )
          #(Some(v), st)
        }
        _ -> None
      }
    _ -> None
  }
}

pub fn map_iterator_step(
  st: Agent,
  iter_h: Handle,
  cell: Cell,
) -> #(Option(JsVal), Agent) {
  case cell {
    SObject(kind: MapIterator(target:, index:, kind:), ..) if index >= 0 -> {
      let step = case rt_store.cell_get(st, target) {
        SObject(kind: MapObj(entries:), ..) ->
          ordered_entries.next_from(entries, index)
        _ -> None
      }
      case step {
        None -> #(
          None,
          rt_store.cell_set(
            st,
            iter_h,
            SObject(..cell, kind: MapIterator(target:, index: -1, kind:)),
          ),
        )
        Some(#(next_cursor, mk, v)) -> {
          let #(out, st) = case kind {
            MapIterKeys -> #(map_key_to_js(mk), st)
            MapIterValues -> #(v, st)
            MapIterEntries -> rt_obj.new_array(st, [map_key_to_js(mk), v])
          }
          let st =
            rt_store.cell_set(
              st,
              iter_h,
              SObject(
                ..cell,
                kind: MapIterator(target:, index: next_cursor, kind:),
              ),
            )
          #(Some(out), st)
        }
      }
    }
    _ -> #(None, st)
  }
}

pub fn set_iterator_step(
  st: Agent,
  iter_h: Handle,
  cell: Cell,
) -> #(Option(JsVal), Agent) {
  case cell {
    SObject(kind: SetIterator(target:, index:, kind:), ..) if index >= 0 -> {
      let step = case rt_store.cell_get(st, target) {
        SObject(kind: SetObj(entries:), ..) ->
          ordered_entries.next_from(entries, index)
        _ -> None
      }
      case step {
        None -> #(
          None,
          rt_store.cell_set(
            st,
            iter_h,
            SObject(..cell, kind: SetIterator(target:, index: -1, kind:)),
          ),
        )
        Some(#(next_cursor, _mk, v)) -> {
          let #(out, st) = case kind {
            SetIterValues -> #(v, st)
            SetIterEntries -> rt_obj.new_array(st, [v, v])
          }
          let st =
            rt_store.cell_set(
              st,
              iter_h,
              SObject(
                ..cell,
                kind: SetIterator(target:, index: next_cursor, kind:),
              ),
            )
          #(Some(out), st)
        }
      }
    }
    _ -> #(None, st)
  }
}

pub fn string_iterator_step(
  st: Agent,
  h: Handle,
  cell: Cell,
) -> #(Option(JsVal), Agent) {
  case cell {
    SObject(kind: StringIterator(source:, index:), ..) if index >= 0 ->
      case utf8.char_at_offset(source, index) {
        None -> #(
          None,
          rt_store.cell_set(
            st,
            h,
            SObject(..cell, kind: StringIterator(source:, index: -1)),
          ),
        )
        Some(#(ch, next)) -> #(
          Some(mk_string(ch)),
          rt_store.cell_set(
            st,
            h,
            SObject(..cell, kind: StringIterator(source:, index: next)),
          ),
        )
      }
    _ -> #(None, st)
  }
}

pub type ReturnCall {
  NoReturnMethod
  Returned(JsVal)
}

// §7.4.11 steps 3-4, throws are caught not propagated
pub fn call_return(
  st: Agent,
  obj: JsVal,
) -> #(Result(ReturnCall, JsVal), Agent) {
  let #(get_c, st) =
    rt_call.try_run(st, fn(st) {
      rt_obj.get_prop(st, obj, StringKey(names.return))
    })
  case get_c {
    ThrowCompletion(e) -> #(Error(e), st)
    NormalCompletion(ret_fn) ->
      case classify(ret_fn) {
        KUndef | KNull -> #(Ok(NoReturnMethod), st)
        _ ->
          case is_callable(st, ret_fn) {
            False -> {
              let #(e, st) =
                rt_val.new_error(
                  st,
                  TypeError,
                  "iterator.return is not a function",
                )
              #(Error(e), st)
            }
            True ->
              case try_call(st, ret_fn, obj, []) {
                #(NormalCompletion(v), st) -> #(Ok(Returned(v)), st)
                #(ThrowCompletion(e), st) -> #(Error(e), st)
              }
          }
      }
  }
}

// original error wins over close errors
pub fn close_and_throw(
  st: Agent,
  obj: JsVal,
  original: JsVal,
) -> #(JsVal, Agent) {
  let #(_ignored, st) = call_return(st, obj)
  #(original, st)
}

pub fn close_throw(st: Agent, obj: JsVal, original: JsVal) -> a {
  let #(thrown, st) = close_and_throw(st, obj, original)
  rt_store.throw(st, thrown)
}

pub fn close_throw_type(st: Agent, obj: JsVal, msg: String) -> a {
  let #(err, st) = rt_val.new_error(st, TypeError, msg)
  close_throw(st, obj, err)
}

// §7.4.11 normal completion
pub fn iterator_close_normal(st: Agent, obj: JsVal) -> Agent {
  case call_return(st, obj) {
    #(Ok(NoReturnMethod), st) -> st
    #(Ok(Returned(v)), st) ->
      case rt_val.is_object(v) {
        True -> st
        False ->
          rt_val.throw_type_error(st, "Iterator return result is not an object")
      }
    #(Error(thrown), st) -> rt_store.throw(st, thrown)
  }
}

// on throw, close iter then rethrow the original
pub fn or_close(
  st: Agent,
  iter: JsVal,
  body: fn(Agent) -> #(b, Agent),
  cont: fn(b, Agent) -> #(a, Agent),
) -> #(a, Agent) {
  case rt_call.try_run(st, body) {
    #(NormalCompletion(v), st) -> cont(v, st)
    #(ThrowCompletion(thrown), st) -> close_throw(st, iter, thrown)
  }
}

type EntrySink =
  fn(Agent, JsVal, JsVal) -> Agent

// §24.1.1.2
pub fn add_entries_with_sink(
  st: Agent,
  target: JsVal,
  iterable: JsVal,
  add_entry: EntrySink,
) -> #(JsVal, Agent) {
  let #(rec, st) = get_iterator_sync(st, iterable)
  add_entries_with_sink_loop(st, target, rec, add_entry)
}

// throws from next, done or value skip close. throws from entry reads or the sink close first
fn add_entries_with_sink_loop(
  st: Agent,
  target: JsVal,
  rec: IteratorRecord,
  add_entry: EntrySink,
) -> #(JsVal, Agent) {
  use step, done, st <- iterator_step_result(st, rec)
  case done {
    True -> #(target, st)
    False -> {
      let #(entry, st) = rt_obj.get_prop(st, step, StringKey(names.value))
      case rt_val.is_object(entry) {
        True -> {
          use k, st <- or_close(st, rec.iterator, fn(st) {
            rt_obj.get_prop(st, entry, StringKey(Index(0)))
          })
          use v, st <- or_close(st, rec.iterator, fn(st) {
            rt_obj.get_prop(st, entry, StringKey(Index(1)))
          })
          use Nil, st <- or_close(st, rec.iterator, fn(st) {
            #(Nil, add_entry(st, k, v))
          })
          add_entries_with_sink_loop(st, target, rec, add_entry)
        }
        False ->
          close_throw_type(
            st,
            rec.iterator,
            "Iterator value "
              <> rt_val.type_of(st, entry)
              <> " is not an entry object",
          )
      }
    }
  }
}

pub fn add_entries_from_iterable(
  st: Agent,
  target: JsVal,
  iterable: JsVal,
  adder: JsVal,
) -> #(JsVal, Agent) {
  use st, k, v <- add_entries_with_sink(st, target, iterable)
  let #(_, st) = call(st, adder, target, [k, v])
  st
}

// drains values into a set or weakset constructor
pub fn add_values_from_iterable(
  st: Agent,
  target: JsVal,
  iterable: JsVal,
  adder: JsVal,
) -> #(JsVal, Agent) {
  let #(rec, st) = get_iterator_sync(st, iterable)
  add_values_from_iterable_loop(st, target, rec, adder)
}

fn add_values_from_iterable_loop(
  st: Agent,
  target: JsVal,
  rec: IteratorRecord,
  adder: JsVal,
) -> #(JsVal, Agent) {
  use step, done, st <- iterator_step_result(st, rec)
  case done {
    True -> #(target, st)
    False -> {
      let #(v, st) = rt_obj.get_prop(st, step, StringKey(names.value))
      use _add_result, st <- or_close(st, rec.iterator, fn(st) {
        call(st, adder, target, [v])
      })
      add_values_from_iterable_loop(st, target, rec, adder)
    }
  }
}

// §27.5.3.8 steps 7.a.iii-v, the value of a result that says its iterator is done.
// None is for one that yield* hands on without a look at its value
pub fn read_delegated(st: Agent, result: JsVal) -> #(Option(JsVal), Agent) {
  use done, st <- read_done(st, result)
  case done {
    True -> {
      let #(v, st) = rt_obj.get_prop(st, result, StringKey(names.value))
      #(Some(v), st)
    }
    False -> #(None, st)
  }
}

// §7.4.5 + §7.4.6, always reads value
pub fn read_iter_result(st: Agent, res: JsVal) -> #(#(Bool, JsVal), Agent) {
  case rt_val.is_object(res) {
    True -> {
      let #(done, st) = rt_obj.get_prop(st, res, StringKey(names.done))
      let #(val, st) = rt_obj.get_prop(st, res, StringKey(names.value))
      #(#(rt_val.to_boolean(done), val), st)
    }
    False -> rt_val.throw_type_error(st, "Iterator result is not an object")
  }
}
